module Migrations (tests) where

import Palaver.Language (Language (English))
import TestSupport (left, right)
import TaskFixture (fixedTask)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, void)
import Data.Text (Text)
import Data.Text.IO qualified as T
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Palaver.Db.Connection
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Task
import Palaver.Learning.Store
import Data.Time (UTCTime (..), fromGregorian)
import Palaver.Exercise.Production (ProductionCheck (NotChecked))
import Palaver.Learning.Task (Submission (Answer), evaluateSubmission)
import Palaver.Learning.Types
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (openTempFile, hClose)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "schema migrations"
    [ testCase "adopt v10 and reopen" $ temporary $ \file -> do
        before <- withDatabase file $ \db -> do
            legacy db
            before <- durable db "sessions" "memory"
            initialize db "A" >>= (@?= Right ())
            durable db "browser_sessions" "review_schedules" >>= (@?= before)
            pure before
        withDatabase file $ \db -> do
            initialize db "A" >>= (@?= Right ())
            durable db "browser_sessions" "review_schedules" >>= (@?= before)
            checkVersion db 12
            rows <- SQL.query_ db "SELECT run_id,status,teaching_run,revision FROM runs ORDER BY rowid"
            (rows :: [(Text,Text,Maybe Text,Maybe Text)]) @?=
                [("teaching","expired",Nothing,Nothing),("review","completed",Nothing,Nothing)
                ,("abandoned","abandoned",Nothing,Nothing),("check","needs-practice",Just "teaching",Nothing)]
            (SQL.query_ db "PRAGMA foreign_key_check" :: IO [[SQLite.SQLData]]) >>= (@?= [])
            activityAccess "A" db "reader" (AttemptActivity "old-attempt") >>= (@?= ArchivedActivity)
            activityAccess "A" db "stranger" (AttemptActivity "old-attempt") >>= (@?= MissingActivity)
    , testCase "same build resumes, replacement frees the scope" $ temporary $ \file -> do
        let article = ArticleData (ArticleCard "Katze" ["der","die","das"] "die")
            kind = Guided "lesson"
            entries = [PlanEntry (AuthoredStep "article" Nothing) (AttemptSeed 17)]
            create revision db rid = startRun revision db "reader" (RunId rid) "course" kind English entries >>= right
        partial <- withDatabase file $ \db -> do
            initialize db "A" >>= right
            SQL.execute_ db "INSERT INTO learners VALUES ('reader','then','now')"
            void (create "A" db "first")
            void (createAttempt "A" (fixedTask article) db "reader" "partial" (RunId "first") 0 >>= right)
            let wrong = Answer "das"
            completeAttempt "A" (fixedTask article) db "reader" (UTCTime (fromGregorian 2025 1 1) 0) "partial" wrong
                (evaluateSubmission NotChecked wrong) >>= right
        withDatabase file $ \db -> do
            findAttempt "A" (fixedTask article) db "reader" "partial" >>= (@?= Right partial)
            initialize db "A" >>= right
            findAttempt "A" (fixedTask article) db "reader" "partial" >>= (@?= Right partial)
            initialize db "B" >>= right
            access <- activityAccess "B" db "reader" (RunActivity (RunId "first"))
            access @?= ArchivedActivity
            replacement <- create "B" db "replacement"
            runId replacement @?= RunId "replacement"
            initialize db "A" >>= right
            activityAccess "A" db "reader" (AttemptActivity "partial") >>= (@?= ArchivedActivity)
    , testCase "failed migration restores rows, indexes, version and FK enforcement" $ temporary $ \file ->
        withDatabase file $ \db -> do
            legacy db
            SQL.execute_ db "PRAGMA foreign_keys=OFF"
            SQL.execute_ db "UPDATE unit_placements SET origin_run='missing'"
            SQL.execute_ db "PRAGMA foreign_keys=ON"
            before <- durable db "sessions" "memory"
            catalog <- schema db
            initialize db "B" >>= void . left -- foreign_key_check rejects the migration
            durable db "sessions" "memory" >>= (@?= before)
            schema db >>= (@?= catalog)
            checkVersion db 0
            (SQL.query_ db "PRAGMA foreign_keys" :: IO [SQL.Only Int]) >>= (@?= [SQL.Only 1])
    , testCase "reopen checks existing foreign keys and rolls back archival" $ temporary $ \file -> do
        withDatabase file $ \db -> do
            legacy db
            initialize db "A" >>= right
            SQL.execute_ db "UPDATE runs SET revision='A',status='active' WHERE run_id='teaching'"
            SQL.execute_ db "PRAGMA foreign_keys=OFF"
            SQL.execute_ db "UPDATE unit_placements SET origin_run='missing'"
        withDatabase file $ \db -> do
            initialize db "B" >>= void . left -- the current layout rejects broken foreign keys
            (SQL.query_ db "SELECT revision FROM runs WHERE run_id='teaching'" :: IO [SQL.Only Text]) >>= (@?= [SQL.Only "A"])
            (SQL.query_ db "PRAGMA foreign_keys" :: IO [SQL.Only Int]) >>= (@?= [SQL.Only 1])
    , testCase "refuse foreign, incomplete and future layouts" $
        forM_ [("CREATE TABLE foreign_data(content)",0),("CREATE TABLE learning_schema(family,version,revision)",0),("PRAGMA user_version=99",99)] $ \(setup,version) ->
            withDatabase (DatabasePath ":memory:") $ \db -> do
                SQL.execute_ db setup
                before <- schema db
                initialize db "A" >>= void . left -- unsupported schema
                schema db >>= (@?= before)
                checkVersion db version
    ]

legacy :: SQL.Connection -> IO ()
legacy db = forM_ ["schema/learning-baseline.sql","test/fixtures/migration/v10.sql"] $
    \file -> T.readFile file >>= SQLite.exec (SQL.connectionHandle db)

schema :: SQL.Connection -> IO [[SQLite.SQLData]]
schema db = SQL.query_ db "SELECT * FROM sqlite_schema ORDER BY type,name"

checkVersion :: SQL.Connection -> Int -> IO ()
checkVersion db n = SQL.query_ db "PRAGMA user_version" >>= (@?= [SQL.Only n])

durable :: SQL.Connection -> Text -> Text -> IO [[[SQLite.SQLData]]]
durable db sessions schedules = forM tables $ \table ->
    SQL.query_ db (SQL.Query ("SELECT rowid,* FROM " <> table <> " ORDER BY rowid"))
  where tables = ["learners",sessions,"introductions","lesson_completions","unit_placements","course_activity",schedules,"review_events"]

temporary :: (DatabasePath -> IO a) -> IO a
temporary action = do
    tmp <- getTemporaryDirectory
    bracket (do (file,h) <- openTempFile tmp "palaver-migration"; hClose h; pure file) removeFile (action . DatabasePath)
