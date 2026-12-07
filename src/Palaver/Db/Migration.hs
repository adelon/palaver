module Palaver.Db.Migration (initialize) where

import Control.Exception (bracket_)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Palaver.Version.Activity (ActivityRevision)
import Palaver.Db.Connection (DatabasePath (..), withDatabase, withImmediateTransactionEither)
import Paths_palaver (getDataFileName)

type Catalog = [(Text,Text,Text)]

catalog :: SQL.Connection -> IO Catalog
catalog conn = SQL.query_ conn "SELECT type,name,sql FROM main.sqlite_schema WHERE name NOT GLOB 'sqlite_*' ORDER BY type,name"

script :: SQL.Connection -> FilePath -> IO ()
script conn path = getDataFileName path >>= T.readFile >>= SQLite.exec (SQL.connectionHandle conn)

baseline :: SQL.Connection -> IO ()
baseline conn = script conn "schema/learning-baseline.sql"

migrations :: [(Int,FilePath)]
migrations =
    [ (11,"schema/migrations/011-activity-revision.sql")
    , (12,"schema/migrations/012-reconstruct-attempts.sql")
    ]

initialize :: SQL.Connection -> ActivityRevision -> IO (Either Text ())
initialize conn revision = do
    -- SQLite only changes foreign_keys outside a transaction. This connection
    -- is held exclusively until the rebuilt references have been checked.
    outcome <- bracket_ (SQL.execute_ conn "PRAGMA foreign_keys=OFF") (SQL.execute_ conn "PRAGMA foreign_keys=ON") $
        withImmediateTransactionEither conn $ runExceptT $ do
            migrate conn
            liftIO (archiveOtherRevisions conn revision)
            violations <- liftIO (SQL.query_ conn "PRAGMA foreign_key_check" :: IO [(Text,Maybe Int,Text,Int)])
            unless (null violations) (throwE ("Invalid database foreign keys: " <> T.pack (show (take 3 violations))))
    case outcome of
        Left err -> pure (Left err)
        Right () -> do
            void (SQL.query_ conn "PRAGMA journal_mode=WAL" :: IO [SQL.Only Text])
            pure (Right ())

migrate :: SQL.Connection -> ExceptT Text IO ()
migrate conn = do
    [SQL.Only version] <- liftIO (SQL.query_ conn "PRAGMA user_version")
    actual <- liftIO (catalog conn)
    let entryVersion = if version == 0 then 10 else version
    unless (entryVersion `elem` (10 : map fst migrations)) $
        throwE ("Unknown Palaver database version " <> T.pack (show version))
    if version == 0 && null actual then liftIO (baseline conn)
    else do
        expected <- liftIO $ withDatabase (DatabasePath ":memory:") $ \reference -> do
            baseline reference
            forM_ (takeWhile ((<= entryVersion) . fst) migrations) (script reference . snd)
            catalog reference
        unless (actual == expected) $
            throwE ("Unrecognized database layout at version " <> T.pack (show version) <> ": " <> T.intercalate ", " [name | (_,name,_) <- actual])
        when (entryVersion == 10) $ do
            rows <- liftIO (SQL.query_ conn "SELECT family,version FROM learning_schema")
            unless (rows == [("target-courses" :: Text,10 :: Int)]) (throwE "Unrecognized schema-10 family or version")
    forM_ (dropWhile ((<= entryVersion) . fst) migrations) $ \(next,path) -> liftIO $ do
        script conn path
        SQL.execute_ conn (SQL.Query ("PRAGMA user_version=" <> T.pack (show next)))

archiveOtherRevisions :: SQL.Connection -> ActivityRevision -> IO ()
archiveOtherRevisions conn revision =
    SQL.execute conn "UPDATE runs SET revision=NULL,status=CASE WHEN status='active' THEN 'expired' ELSE status END WHERE revision<>?" (SQL.Only revision)
