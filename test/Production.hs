module Production (tests) where

import Palaver.Language (Language (English, German, Swedish))
import Palaver.GF.Presentation (Presentation (Natural))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Palaver.Content.Load (LoadedContent (..))
import TestSupport (left, right)
import TaskFixture (fixedTask)
import Control.Monad (forM_, void)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import Palaver.Db.Connection
import Palaver.Exercise.Attempt
import Palaver.Exercise.Live (Exercise (ProductionExercise))
import Palaver.Exercise.Production
import Palaver.Exercise.Task
import Palaver.GF.Grammar
import Palaver.GF.Resources
import Palaver.GF.Types
import Palaver.Learning.Store
import Palaver.Learning.Task
import Palaver.Learning.Problem (Problem (BrokenInvariant))
import Palaver.Types (AttemptId (..))
import Palaver.Learning.Types

tests :: IO LoadedContent -> TestTree
tests published = testGroup "production"
    [ testCase "recognition, spelling and focused feedback" (published >>= checkRecognition . loadedRegistry)
    , testCase "saved draft, completion and retry" checkPersistence
    ]

checkRecognition :: Registry -> IO ()
checkRecognition registry = do
    grammar <- right (registryGrammar registry LearningGrammar)
    swedish <- right (registryProfile registry LearningGrammar (Natural Swedish))
    german <- right (registryProfile registry LearningGrammar (Natural German))
    fox <- right (checkExpression grammar "IndefN_Utt fox_N")
    germanFox <- right (checkExpression grammar "DefN_Utt fox_N")
    let assess policy answer observation = right (assessProduction policy ["en räv"] observation answer emptyProductionState)
        native presentation expr models answer = do
            result <- recognizeChecked grammar presentation expr (prepareProductionInput models answer) >>= right
            pure (ProductionRecognized result)
    forM_ [("en räv",ProductionAccepted),("  En ra\x0308v.  ",ProductionAccepted),("en rav",ProductionAcceptedWithMarks)] $ \(answer,expected) -> do
        observation <- native swedish fox ["en räv"] answer
        state <- assess AllowSwedishMarkOmission answer observation
        assertEqual "Native acceptance retains exact submitted text and the spelling outcome (history)" [ProductionSubmission answer expected] (productionHistory state)
        assertBool "Native acceptance retains exact submitted text and the spelling outcome (succeeded)" (productionSucceeded state)
        assertEqual "Production state round trip" (Right state) (readProductionState (productionStateValue state))
    forM_ ["en råv","en hund"] $ \answer -> do
        observation <- native swedish fox ["en räv"] answer
        state <- assess AllowSwedishMarkOmission answer observation
        assertBool "Wrong marks and a different noun are not mark omission" (not (productionSucceeded state))
    contrary <- assess AllowSwedishMarkOmission "en rav" (ProductionRecognized OtherInterpretations)
    assertBool "A recognized different meaning wins over spelling tolerance" (not (productionSucceeded contrary))
    strict <- assess StrictOrthography "en rav" (ProductionRecognized (InputRejected FailedToParse))
    assertBool "Mark omission requires an explicit policy" (not (productionSucceeded strict))
    forM_ [("Der Fuchs.",True),("der fuchs",False)] $ \(answer,expected) -> do
        observation <- native german germanFox ["der Fuchs"] answer
        state <- right (assessProduction StrictOrthography ["der Fuchs"] observation answer emptyProductionState)
        assertEqual "Sentence typography does not erase German noun capitals" expected (productionSucceeded state)
    forM_ [ProductionRecognized (RecognitionLimited TimeLimit),ProductionUnavailable,NotChecked] $ \check -> do
        state <- assess AllowSwedishMarkOmission "en räv" check
        assertEqual "Inconclusive checking saves the draft without grading (draft)" "en räv" (productionDraft state)
        assertEqual "Inconclusive checking saves the draft without grading (history)" [] (productionHistory state)
        assertBool "Inconclusive checking saves the draft without grading (not succeeded)" (not (productionSucceeded state))
    blank <- assess StrictOrthography " " NotChecked
    assertEqual "Blank input is not a graded mistake (feedback)" (Just ProductionEmpty) (productionFeedback blank)
    assertEqual "Blank input is not a graded mistake (history)" [] (productionHistory blank)
    let emojiAnswer n = assessProduction StrictOrthography ["en räv"] NotChecked (T.replicate n "🙂") emptyProductionState
    _ <- right (emojiAnswer 512)
    void (left (emojiAnswer 513))
    void (left (assessProduction StrictOrthography ["en räv"] NotChecked (T.replicate 513 "a") emptyProductionState))
    assertEqual "A transposed token gets a focused hint" (ReplaceToken "rvä" "räv") (compareProduction "en rvä" "en räv")
    assertEqual "A missing word gets a focused hint" (InsertToken "en") (compareProduction "räv" "en räv")
    assertEqual "An extra word gets a focused hint" (OmitToken "stor") (compareProduction "en stor räv" "en räv")
    assertEqual "Several changes do not become a misleading token correction" WholeModel (compareProduction "ett stort hus" "en räv")

checkPersistence :: IO ()
checkPersistence =
    withDatabase (DatabasePath ":memory:") $ \conn -> do
        right =<< initialize conn "production-fixture"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
        now <- getCurrentTime
        let task = ProductionData $ ProductionCard
                { productionPrompt = "a fox"
                , productionGrammar = LearningGrammar
                , productionExpression = "IndefN_Utt fox_N"
                , productionAnswers = ["en räv"]
                , productionOrthography = AllowSwedishMarkOmission
                }
            create key = do
                let rid = RunId key; aid = AttemptId key
                _ <- right =<< startRun "production-fixture" conn "learner" rid "a1-sv" (Guided (LessonId key)) English [PlanEntry (AuthoredStep "produce" Nothing) (AttemptSeed 1)]
                right =<< createAttempt "production-fixture" (fixedTask task) conn "learner" aid rid 0
            submit attempt check submission = completeAttempt "production-fixture" (fixedTask task) conn "learner" now (attemptId attempt) submission (evaluateSubmission check submission)
            stateOf attempt = right (readProductionState (attemptState attempt))
            rejected = ProductionRecognized (InputRejected FailedToParse)
        attempt <- create "typed"
        let overwrite state = SQL.execute conn "UPDATE attempts SET state=? WHERE attempt_id=?"
                (encodeJson (productionStateValue state),unAttemptId (attemptId attempt))
        forM_ [emptyProductionState{productionDraft="en räv",productionFeedback=Just ProductionCorrect},
               emptyProductionState{productionRevealed=True,productionFeedback=Just ProductionEmpty}] $ \impossible -> do
            overwrite impossible
            bad <- findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId attempt)
            case bad of Left (BrokenInvariant _) -> pure (); other -> assertFailure ("A pending row rejects unreachable feedback, got " <> show other)
        overwrite emptyProductionState
        let retryState count = ProductionState False (T.pack (show count))
                [ProductionSubmission (T.pack (show n)) ProductionRetryRequired | n <- [1 :: Int .. count]]
                (Just (ProductionRetry UnrecognizedAnswer WholeModel))
            full = retryState 32
            oversized = retryState 33
        assertEqual "A full history can be restored" (Right full) (readProductionState (productionStateValue full))
        overwrite oversized
        corrupted <- findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId attempt)
        assertEqual "An oversized saved history is an integrity error" (Left (BrokenInvariant "Invalid production history")) corrupted
        overwrite emptyProductionState
        invalidHistory <- completeAttempt "production-fixture" (fixedTask task) conn "learner" now (attemptId attempt) (Answer "33")
            (\_ current -> case attemptExercise current of
                ProductionExercise card _ -> Right (Pending (ProductionExercise card oversized))
                _ -> Left (BrokenInvariant "Expected production fixture"))
        assertEqual "An oversized in-memory history is rejected" (Left (BrokenInvariant "Invalid production history")) invalidHistory
        restored <- right =<< findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId attempt)
        assertEqual "The invalid history write rolls back" attempt restored
        first <- right =<< submit attempt rejected (Answer "en rvä")
        duplicate <- right =<< submit first rejected (Answer "en rvä")
        assertEqual "Repeating a pending request does not duplicate history" duplicate first
        reopened <- right =<< findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId first)
        state <- stateOf reopened
        assertEqual "Draft and focused feedback survive reload (draft)" "en rvä" (productionDraft state)
        assertEqual "Draft and focused feedback survive reload (feedback)" (Just (ProductionRetry UnrecognizedAnswer (ReplaceToken "rvä" "räv"))) (productionFeedback state)
        limited <- right =<< submit reopened (ProductionRecognized (RecognitionLimited TreeLimit)) (Answer "a saved draft")
        limitedState <- stateOf limited
        assertEqual "An inconclusive attempt retains earlier history (draft)" "a saved draft" (productionDraft limitedState)
        assertEqual "An inconclusive attempt retains earlier history (history)" (productionHistory state) (productionHistory limitedState)
        accepted <- right =<< submit limited rejected (Answer "en rav")
        acceptedState <- stateOf accepted
        assertBool "Final production state and receipt commit together (succeeded)" (productionSucceeded acceptedState)
        assertEqual "Final production state and receipt commit together (history)" 2 (length (productionHistory acceptedState))
        retried <- right =<< submit accepted NotChecked (Answer "en rav")
        assertEqual "Completion retry returns the frozen state without recognition" retried accepted
        conflict <- submit accepted NotChecked (Answer "en räv")
        void (left conflict)
        longAttempt <- create "many-retries"
        let retries = map (T.pack . show) [1..35 :: Int]
        forM_ retries $ \answer -> right =<< submit longAttempt rejected (Answer answer)
        _ <- right =<< submit longAttempt (ProductionRecognized ExpectedTreeFound) (Answer "en räv")
        final <- right =<< findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId longAttempt)
        finalState <- stateOf final
        assertEqual "Only the latest 32 graded answers survive reload"
            (map (\answer -> ProductionSubmission answer ProductionRetryRequired) (drop 4 retries)
                <> [ProductionSubmission "en räv" ProductionAccepted])
            (productionHistory finalState)
        assisted <- create "assisted"
        bypass <- submit assisted NotChecked FinishAssisted
        void (left bypass)
        saved <- right =<< submit assisted rejected (Answer "<draft>")
        revealed <- right =<< modifyAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId saved) revealState
        shown <- stateOf revealed
        assertEqual "Reveal preserves the draft/history and clears stale retry feedback (draft)" "<draft>" (productionDraft shown)
        assertEqual "Reveal preserves the draft/history and clears stale retry feedback (feedback)" Nothing (productionFeedback shown)
        assertEqual "Reveal preserves the draft/history and clears stale retry feedback (history)" 1 (length (productionHistory shown))
        afterReveal <- submit revealed (ProductionRecognized ExpectedTreeFound) (Answer "en räv")
        void (left afterReveal)
        finished <- right =<< submit revealed NotChecked FinishAssisted
        assertEqual "Assisted completion preserves the response and records the help used (response)" (attemptState revealed) (attemptState finished)
        assertEqual "Assisted completion preserves the response and records the help used (evidence)" (Just AssistedPractice) (fmap resultEvidence (attemptResult finished))
        rollback <- create "rollback"
        invalid <- completeAttempt "production-fixture" (fixedTask task) conn "learner" now (attemptId rollback) FinishAssisted
            (\_ _ -> Right (CompleteWithState (attemptExercise revealed) Unassessed))
        void (left invalid)
        unchanged <- right =<< findAttempt "production-fixture" (fixedTask task) conn "learner" (attemptId rollback)
        assertEqual "A rejected completion rolls back the new task state" rollback unchanged
        [SQL.Only events] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
        assertEqual "Guided production never schedules a review" 0 events
