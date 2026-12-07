module CommunicationStore (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Palaver.Content.Load (LoadedContent (..))
import TestSupport (left, right)
import TaskFixture (fixedTask)
import Palaver.Language (Language (..))
import Control.Exception (bracket)
import Control.Monad (void)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import FSRS.Types (Rating (..))
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday.Case (EverydayCase (GiveLocation), Place (Hotel, Station), Location (Near))
import Palaver.Content.Communication.Material
import Palaver.Content.Communication.Response
import Palaver.Content.Course
import Palaver.Db.Connection
import Palaver.Exercise.Attempt
import Palaver.Exercise.Live
import Palaver.Exercise.Task
import Palaver.Exercise.Production (ProductionCheck (NotChecked))
import Palaver.GF.Resources
import Palaver.Learning.Store
import Palaver.Learning.Task
import Palaver.Learning.Types
import Palaver.Speech.Plan
import Palaver.Types (AttemptId (..))
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)

tests :: IO LoadedContent -> TestTree
tests published = testGroup "communication store"
    [ testCase "review evidence, disclosure and durable retries" (published >>= exercise . loadedRegistry)
    ]

exercise :: Registry -> IO ()
exercise registry0 = do
    let selected mode = ResponseTask ShortEcho (ResponseCase Possession "book_N") mode
        daily = ResponseTask (ContextualReply Negative) (ResponseCase Possession "book_N") Study
        location = EverydayTask (GiveLocation Hotel (Near Station)) TypedRecall
    registry <- resolveRequests registry0 (foldMap (communicationRequests Mandarin [English]) [selected TypedRecall,daily,location]) >>= right
    let snapshot task = do
            materials <- prepareCommunication registry Map.empty Mandarin [English] task
            material <- maybe (Left "Missing material") Right (Map.lookup English materials)
            pure (CommunicationData (CommunicationCard task material))
    typed <- right (snapshot (selected TypedRecall))
    mental <- right (snapshot (selected MentalRecall))
    study <- right (snapshot daily)
    locationTask <- right (snapshot location)
    let locationPlan = [PlanEntry (RecallCard (ConstructionBinding (ReviewFamilyId "give-location") 0)) (AttemptSeed 9)]
    tmp <- getTemporaryDirectory
    bracket (openTempFile tmp "palaver-construction.sqlite3") (removeFile . fst) $ \(path,handle) -> do
        hClose handle
        withDatabase (DatabasePath path) $ \conn -> do
            right =<< initialize conn "everyday"
            SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
            _ <- right =<< startRun "everyday" conn "learner" (RunId "location") "fixture" (ReviewOnly Nothing) English locationPlan
            _ <- right =<< createAttempt "everyday" (fixedTask locationTask) conn "learner" (AttemptId "location") (RunId "location") 0
            pure ()
        withDatabase (DatabasePath path) $ \conn -> do
            right =<< initialize conn "everyday"
            saved <- right =<< findRun "everyday" conn "learner" (RunId "location")
            attempt <- right =<< findAttempt "everyday" (fixedTask locationTask) conn "learner" (AttemptId "location")
            assertEqual "Reopening preserves the everyday review binding and its realized task (binding)" locationPlan (runPlan saved)
            assertEqual "Reopening preserves the everyday review binding and its realized task (task)" locationTask (attemptData attempt)
    withDatabase (DatabasePath ":memory:") $ \conn -> do
        right =<< initialize conn "communication-fixtures"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
        now <- getCurrentTime
        let learner = "learner"
            course = "fixture"
            family = ReviewFamilyId "possession-echo"
            create suffix task = do
                let rid = RunId suffix; aid = AttemptId suffix
                    binding = ConstructionBinding family (if task == mental then 1 else 0)
                    plan = [PlanEntry (RecallCard binding) (AttemptSeed 17)]
                assertEqual "Plan must preserve selected case" (Right plan) (parseJson parsePlan (encodeJson (planValue plan)))
                _ <- right =<< startRun "communication-fixtures" conn learner rid course (ReviewOnly Nothing) English plan
                right =<< createAttempt "communication-fixtures" (fixedTask task) conn learner aid rid 0
            submit attempt submission = completeAttempt "communication-fixtures" (fixedTask (attemptData attempt)) conn learner now (attemptId attempt) submission (evaluateSubmission NotChecked submission)
            reveal attempt = right =<< modifyAttempt "communication-fixtures" (fixedTask (attemptData attempt)) conn learner (attemptId attempt) revealState
            count = do
                [SQL.Only n] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
                pure n
            schedules = SQL.query_ conn "SELECT card,schedule FROM review_schedules" :: IO [(Text,Text)]
            eventRating attempt = do
                [SQL.Only rating] <- SQL.query conn "SELECT rating FROM review_events WHERE attempt_id=?" (SQL.Only (unAttemptId (attemptId attempt))) :: IO [SQL.Only Text]
                pure rating
        first <- create "auto-good" typed
        let supported = Set.singleton Mandarin
        assertBool "Question audio before reveal" (lookup "question" (availableSpeechParts supported Mandarin first) /= Nothing)
        assertEqual "Model audio concealed" Nothing (lookup "model" (availableSpeechParts supported Mandarin first))
        completed <- right =<< submit first (Answer "有")
        repeated <- right =<< submit first (Answer "有")
        assertEqual "Automatic completion retry is idempotent" repeated completed
        assertBool "Model audio after completion" (lookup "model" (availableSpeechParts supported Mandarin completed) /= Nothing)
        conflict <- submit first (SelfRate Good)
        void (left conflict)
        grade <- eventRating first
        assertEqual "Echo earns Good" "good" grade
        empty <- create "empty-response" typed
        emptyPending <- right =<< submit empty (Answer "  ")
        assertEqual "Empty input has retry feedback but supplies no independent response (feedback)" (Just EmptyAnswer) (feedbackPending (attemptExercise emptyPending))
        assertEqual "Empty input has retry feedback but supplies no independent response (response)" Nothing (savedResponse (attemptExercise emptyPending))
        emptyShown <- reveal emptyPending
        emptyRating <- submit emptyShown (SelfRate Good)
        void (left emptyRating)
        _ <- right =<< submit emptyShown FinishUnassessed
        alternative <- create "alternative" typed
        _ <- right =<< submit alternative (Answer "我有书")
        altGrade <- eventRating alternative
        assertEqual "Appropriate full clause misses explicit short-echo objective" "again" altGrade
        denied <- modifyAttempt "communication-fixtures" (fixedTask (attemptData alternative)) conn learner (attemptId alternative) revealState
        void (left denied)
        unknown <- create "unknown-retry" typed
        before <- schedules
        pending <- right =<< submit unknown (Answer "对")
        after <- schedules
        assertEqual "Unknown response leaves schedule and attempt open (attempt)" Nothing (attemptResult pending)
        assertEqual "Unknown response leaves schedule and attempt open (schedule)" before after
        assertEqual "Unknown response survives reload" (Just "对") (savedResponse (attemptExercise pending))
        assertEqual "Unknown feedback persists as a reason rather than English copy" (Just UnknownAnswer) (feedbackPending (attemptExercise pending))
        reopened <- right =<< createAttempt "communication-fixtures" (fixedTask typed) conn learner (AttemptId "ignored") (attemptRun unknown) 0
        assertEqual "Reopening preserves the resolved task and saved state" pending reopened
        _ <- right =<< submit pending (Answer "有")
        fallback <- create "fallback" typed
        _ <- right =<< submit fallback (Answer "对")
        shown <- reveal fallback
        assertEqual "Reveal retains independent response" (Just "对") (savedResponse (attemptExercise shown))
        assertEqual "Reveal clears feedback asking for another independent answer" Nothing (feedbackPending (attemptExercise shown))
        afterReveal <- submit shown (Answer "有")
        void (left afterReveal)
        rated <- right =<< submit shown (SelfRate Hard)
        assertEqual "Completion evidence is persisted independently of task state" (Just (FallbackAssessment "对" Hard)) (fmap resultEvidence (attemptResult rated))
        fallbackGrade <- eventRating fallback
        assertEqual "Fallback applies chosen rating" "hard" fallbackGrade
        assisted <- create "assisted" typed >>= reveal
        deniedGood <- submit assisted (SelfRate Good)
        void (left deniedGood)
        _ <- right =<< submit assisted FinishAssisted
        assistedGrade <- eventRating assisted
        assertEqual "Assisted production gets Again" "again" assistedGrade
        skipped <- create "unassessed" typed
        beforeSkip <- schedules
        eventsBefore <- count
        saved <- right =<< submit skipped FinishUnassessed
        savedAgain <- right =<< submit skipped FinishUnassessed
        afterSkip <- schedules
        eventsAfter <- count
        assertEqual "Unassessed advances once without touching memory or events (retry)" saved savedAgain
        assertEqual "Unassessed advances once without touching memory or events (memory)" beforeSkip afterSkip
        assertEqual "Unassessed advances once without touching memory or events (events)" eventsBefore eventsAfter
        finishedRun <- right =<< findRun "communication-fixtures" conn learner (attemptRun skipped)
        assertEqual "Unassessed completes the run" Completed (runStatus finishedRun)
        mentalAttempt <- create "mental" mental >>= reveal
        _ <- right =<< submit mentalAttempt (SelfRate Good)
        mentalGrade <- eventRating mentalAttempt
        assertEqual "Declared mental recall is not penalized for reveal" "good" mentalGrade
        events <- count
        assertEqual "Exactly six rated completions" 6 events
        _ <- right =<< startRun "communication-fixtures" conn learner (RunId "study") course (Guided "replies") English [PlanEntry (AuthoredStep "negative-reply" Nothing) (AttemptSeed 17)]
        studied <- right =<< createAttempt "communication-fixtures" (fixedTask study) conn learner (AttemptId "study") (RunId "study") 0
        assertBool "Study discloses the answer and its audio immediately (answer)" (isDisclosed (attemptExercise studied))
        assertBool "Study discloses the answer and its audio immediately (audio)" (lookup "model" (availableSpeechParts supported Mandarin studied) /= Nothing)
        gradedStudy <- submit studied (SelfRate Good)
        void (left gradedStudy)
        assistedStudy <- submit studied FinishAssisted
        void (left assistedStudy)
        result <- right =<< submit studied FinishStudy
        retried <- right =<< submit studied FinishStudy
        eventsAfterStudy <- count
        assertEqual "Study completes idempotently without an SRS event (retry)" result retried
        assertEqual "Study completes idempotently without an SRS event (events)" events eventsAfterStudy
        assertEqual "Study completes idempotently without an SRS event (evidence)" (Just Studied) (fmap resultEvidence (attemptResult result))
        let guided suffix = do
                _ <- right =<< startRun "communication-fixtures" conn learner (RunId suffix) course (Guided (LessonId suffix)) English [PlanEntry (AuthoredStep "echo" Nothing) (AttemptSeed 17)]
                right =<< createAttempt "communication-fixtures" (fixedTask typed) conn learner (AttemptId suffix) (RunId suffix) 0
        required <- guided "required-recall"
        mapM_ (\submission -> submit required submission >>= void . left)
            [FinishStudy,FinishUnassessed,FinishAssisted]
        unchanged <- right =<< findAttempt "communication-fixtures" (fixedTask (attemptData required)) conn learner (attemptId required)
        pendingRun <- right =<< findRun "communication-fixtures" conn learner (attemptRun required)
        assertEqual "Rejected bypass leaves required recall outstanding (attempt)" required unchanged
        assertEqual "Rejected bypass leaves required recall outstanding (cursor)" 0 (runCursor pendingRun)
        assertEqual "Rejected bypass leaves required recall outstanding (status)" Active (runStatus pendingRun)
        wrong <- right =<< submit required (Answer "没有")
        assertEqual "A covered wrong guided answer remains pending" Nothing (attemptResult wrong)
        unknownGuided <- right =<< submit wrong (Answer "对")
        assertEqual "An unknown guided answer can be retried or compared with the model" (Just UnknownAnswer) (feedbackPending (attemptExercise unknownGuided))
        guidedShown <- reveal unknownGuided
        deniedIndependent <- submit guidedShown (Answer "有")
        void (left deniedIndependent)
        helped <- right =<< submit guidedShown FinishAssisted
        helpedRetry <- right =<< submit guidedShown FinishAssisted
        assertEqual "Helped practice completes once with distinct evidence (retry)" helped helpedRetry
        assertEqual "Helped practice completes once with distinct evidence (evidence)" (Just AssistedPractice) (fmap resultEvidence (attemptResult helped))
        independent <- guided "answered-recall"
        answered <- right =<< submit independent (Answer "有")
        assertEqual "Guided recall retains its checked answer rather than collapsing it into exposure" (Just (AutomaticResponse "有" Achieved)) (fmap resultEvidence (attemptResult answered))
        eventsAfterGuided <- count
        assertEqual "Guided answers and assisted practice never create review events" events eventsAfterGuided
