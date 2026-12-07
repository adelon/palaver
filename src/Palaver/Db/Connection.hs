module Palaver.Db.Connection (
    AppDb,
    AppDbError (..),
    DatabasePath (..),
    closeAppDb,
    openAppDb,
    withImmediateTransaction,
    withImmediateTransactionEither,
    withAppDb,
    withDatabase,
) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (Exception, bracket, bracketOnError, evaluate, mask, onException, throwIO)
import qualified Database.SQLite.Simple as SQLite

newtype DatabasePath = DatabasePath {unDatabasePath :: FilePath}
    deriving stock (Eq, Show)

newtype AppDb = AppDb (MVar (Maybe SQLite.Connection))

data AppDbError = AppDbClosed
    deriving stock (Eq, Show)

instance Exception AppDbError

openDatabase :: DatabasePath -> IO SQLite.Connection
openDatabase path =
    bracketOnError
        (SQLite.open (unDatabasePath path))
        closeDatabase
        (\conn -> configureDatabase conn >> pure conn)

closeDatabase :: SQLite.Connection -> IO ()
closeDatabase =
    SQLite.close

openAppDb :: DatabasePath -> IO AppDb
openAppDb path =
    bracketOnError
        (openDatabase path)
        closeDatabase
        (\conn -> AppDb <$> newMVar (Just conn))

closeAppDb :: AppDb -> IO ()
closeAppDb (AppDb connVar) =
    modifyMVar_ connVar $ \maybeConn ->
        case maybeConn of
            Nothing ->
                pure Nothing
            Just conn -> do
                closeDatabase conn
                pure Nothing

withAppDb :: AppDb -> (SQLite.Connection -> IO a) -> IO a
withAppDb (AppDb connVar) action =
    withMVar connVar $ \maybeConn ->
        case maybeConn of
            Nothing ->
                throwIO AppDbClosed
            Just conn ->
                action conn

withDatabase :: DatabasePath -> (SQLite.Connection -> IO a) -> IO a
withDatabase path =
    bracket (openDatabase path) closeDatabase

withImmediateTransaction :: SQLite.Connection -> IO a -> IO a
withImmediateTransaction conn action =
    runImmediateTransaction conn (Commit <$> action)

withImmediateTransactionEither :: SQLite.Connection -> IO (Either err a) -> IO (Either err a)
withImmediateTransactionEither conn action =
    runImmediateTransaction conn $ do
        result <- action
        pure $
            case result of
                Left _ -> Rollback result
                Right _ -> Commit result

data TransactionDecision a
    = Commit a
    | Rollback a

runImmediateTransaction :: SQLite.Connection -> IO (TransactionDecision a) -> IO a
runImmediateTransaction conn action =
    mask $ \restore -> do
        SQLite.execute_ conn "BEGIN IMMEDIATE"
        -- evaluate forces Commit/Rollback inside onException, so an exception
        -- hidden in a lazy decision still rolls back. The result stays lazy.
        decision <- restore (action >>= evaluate) `onException` rollback
        case decision of
            Commit result -> do
                SQLite.execute_ conn "COMMIT" `onException` rollback
                pure result
            Rollback result -> do
                rollback
                pure result
  where
    rollback = SQLite.execute_ conn "ROLLBACK"

configureDatabase :: SQLite.Connection -> IO ()
configureDatabase conn = do
    SQLite.execute_ conn "PRAGMA foreign_keys = ON"
    SQLite.execute_ conn "PRAGMA busy_timeout = 5000"
    SQLite.execute_ conn "PRAGMA synchronous = NORMAL"
