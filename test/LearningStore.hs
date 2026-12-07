module LearningStore (tests) where
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import TestSupport (left, right)
import TaskFixture (fixedTask)
import Palaver.Language (Language (..))
import Control.Exception (try)
import Control.Monad (void)
import Data.Aeson (object, (.=))
import Data.Aeson.Types (parseEither)
import Palaver.GF.Types (GFExpr (..))
import Palaver.Interaction.Types (InteractionState (..), PreparedPredication (..))
import Palaver.Exercise.Live (Exercise (DescriptionExercise))
import Palaver.Interaction.Engine qualified as Interaction
import Palaver.Interaction.Json qualified as Json
import Palaver.Interaction.Types qualified as I
import Palaver.Interaction.Json (parseState)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (addUTCTime)
import Database.SQLite.Simple qualified as SQL
import FSRS.Types (Rating (Good), palaverSchedulerConfigV1, reviewedLastReviewAt, scheduleReviewedCard, schedulerConfigId, schedulerConfigIdText)
import FSRS.Json (canonicalTimestampFromText, cardScheduleFromJson)
import Palaver.Db.Timestamp (floorToMicroseconds)
import Palaver.Content.Course
import Palaver.Content.Vocabulary
import Palaver.Db.Session (StoredSession (..), getOrCreateSession)
import Palaver.Db.Connection
import Palaver.Exercise.Attempt
import Palaver.Exercise.Writing
import Palaver.Exercise.Task
import Palaver.Exercise.Match
import Palaver.Exercise.Production (ProductionCheck (NotChecked))
import Palaver.Learning.Problem
import Palaver.Learning.Store
import Palaver.Learning.Task (Submission (..), evaluateSubmission, submissionValue)
import Palaver.Exercise.Live (readChoiceState)
import Palaver.Speech.Plan (availableSpeechParts)
import Palaver.Script.Character (characterRef)
import Palaver.Types (AttemptId (..))
import Palaver.Learning.Types

tests :: TestTree
tests = testGroup "learning store"
    [ testCase "session identity" checkSessionIdentity
    , testCase "activity timestamps" checkCourseActivity
    , testCase "persisted course, lesson and step identities" checkSavedIds
    , testCase "teaching rollback" checkTeachingRollback
    , testCase "completion, scheduling and archival" checkCompletion
    ]

checkSavedIds :: IO ()
checkSavedIds = withDatabase (DatabasePath ":memory:") $ \conn -> do
    right =<< initialize conn "current"
    SQL.execute_ conn "INSERT INTO learners VALUES ('reader','now','now')"
    SQL.execute_ conn "INSERT INTO lesson_completions VALUES ('reader','course','retired-lesson')"
    facts <- right =<< loadFacts conn "reader" "course"
    assertEqual "retired lessons remain readable" ["retired-lesson"] (completedLessons facts)
    let rid = RunId "current"
    _ <- right =<< startRun "current" conn "reader" rid "course" (Guided "lesson") English
        [PlanEntry (AuthoredStep "study:lexical:apple_N" Nothing) (AttemptSeed 1)]
    SQL.execute_ conn "UPDATE runs SET scope='bad/lesson'"
    findRun "current" conn "reader" rid >>= assertEqual "invalid current scope" (Left (BrokenInvariant "Invalid lesson identity"))
    SQL.execute_ conn "UPDATE runs SET course='bad/course', scope='lesson'"
    findRun "current" conn "reader" rid >>= assertEqual "invalid current course" (Left (BrokenInvariant "Invalid course identity"))
    assertEqual "malformed compound step" (Left "Invalid step identity") (parseStepId "study::apple_N")

checkCompletion :: IO ()
checkCompletion = withDatabase (DatabasePath ":memory:") $ \conn -> do
    right =<< initialize conn "revision"
    SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    let article = ArticleData (ArticleCard "Haus" ["der","die","das"] "das")
        card = ArticleRecall (lexical "house_N")
        learner = "learner"
        run = RunId "review-run"
        aid = AttemptId "attempt"
        payload = Answer "der"
        judge = evaluateSubmission NotChecked (Answer "der")
    _ <- right =<< startRun "revision" conn learner run "a1-de" (ReviewOnly Nothing) English [PlanEntry (RecallCard (VocabularyBinding card)) (AttemptSeed 7)]
    _ <- right =<< createAttempt "revision" (fixedTask article) conn learner aid run 0
    SQL.execute_ conn "UPDATE attempts SET state='{\"choice\":\"der\"}' WHERE attempt_id='attempt'"
    findAttempt "revision" (fixedTask article) conn learner aid >>= assertEqual "A pending reviewed article cannot have a saved selection"
        (Left (BrokenInvariant "Pending article has a terminal selection"))
    SQL.execute_ conn "UPDATE attempts SET state='{\"choice\":null}' WHERE attempt_id='attempt'"
    let expectedText = "2025-01-01T00:00:00.123456Z"
    expected <- right (canonicalTimestampFromText expectedText)
    preEpoch <- right (canonicalTimestampFromText "1969-12-31T23:59:59.999999Z")
    let now = addUTCTime 0.000000789 expected
    assertEqual "Floor the last picosecond before the epoch" preEpoch (floorToMicroseconds (addUTCTime 0.000000999999 preEpoch))
    SQL.execute_ conn "UPDATE course_activity SET last_activity_at='2020-01-01T00:00:00.000000Z'"
    first <- right =<< completeAttempt "revision" (fixedTask article) conn learner now aid payload judge
    retry <- right =<< completeAttempt "revision" (fixedTask article) conn learner now aid payload judge
    assertEqual "Identical retry must return committed feedback after completion" retry first
    changedAnswer <- completeAttempt "revision" (fixedTask article) conn learner now aid (Answer "das") judge
    void (left changedAnswer)
    [SQL.Only count] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
    assertEqual "Exactly one review event" 1 count
    [(event,policy)] <- SQL.query_ conn "SELECT submission,scheduler_policy FROM review_events"
    let configId = schedulerConfigIdText (schedulerConfigId palaverSchedulerConfigV1)
    assertEqual "V1 keeps its historical policy ID" "fsrs-palaver-v1" configId
    assertEqual "Review records the scheduler that calculated it" configId policy
    historical <- right (decodeJson event)
    assertEqual "Durable evidence keeps its historical version and request" (object ["request" .= submissionValue payload, "evidence" .= object
        ["version" .= (1 :: Int),"kind" .= ("automatic" :: Text),"answer" .= ("der" :: Text),"classification" .= ("conflicting" :: Text)]]) historical
    [(activity,reviewed,scheduleJson)] <- SQL.query_ conn
        "SELECT last_activity_at,reviewed_at,schedule FROM review_events JOIN course_activity USING (learner_id,course) JOIN review_schedules USING (learner_id,course,card)"
    schedule <- right (cardScheduleFromJson scheduleJson)
    assertEqual "Activity, review evidence, and FSRS use the same floored instant (activity)" expectedText activity
    assertEqual "Activity, review evidence, and FSRS use the same floored instant (review evidence)" expectedText reviewed
    assertEqual "Activity, review evidence, and FSRS use the same floored instant (FSRS)" (Just expected) (reviewedLastReviewAt <$> scheduleReviewedCard schedule)
    let writingTask = WritingData (WritingCard "hello" "nǐ hǎo" "你" "cmn-hans.4f60" 1 2)
        writingRun = RunId "writing-run"
        writingAid = AttemptId "writing-attempt"
        writingCard = HandwritingRecall (characterRef '你')
    three <- maybe (fail "Invalid fixture count") pure (mistakeCount 3)
    let report = WritingResult (WritingReport QuizCompleted three (RatedWriting Good))
    _ <- right =<< startRun "revision" conn learner writingRun "mandarin-writing" (ReviewOnly Nothing) English [PlanEntry (RecallCard (VocabularyBinding writingCard)) (AttemptSeed 2)]
    _ <- right =<< createAttempt "revision" (fixedTask writingTask) conn learner writingAid writingRun 0
    saved <- right =<< completeAttempt "revision" (fixedTask writingTask) conn learner now writingAid report (evaluateSubmission NotChecked report)
    repeated <- right =<< completeAttempt "revision" (fixedTask writingTask) conn learner now writingAid report (evaluateSubmission NotChecked report)
    assertEqual "Writing report retry must preserve the committed result" repeated saved
    four <- maybe (fail "Invalid fixture count") pure (mistakeCount 4)
    let changed = WritingResult (WritingReport QuizCompleted four (RatedWriting Good))
    changedReport <- completeAttempt "revision" (fixedTask writingTask) conn learner now writingAid changed (evaluateSubmission NotChecked changed)
    void (left changedReport)
    let lessonRun = RunId "lesson-run"
    _ <- right =<< startRun "revision" conn learner lessonRun "a1-de" (Guided "lesson") English [PlanEntry (StudyWord "intro" (lexical "house_N")) (AttemptSeed 1),PlanEntry (StudyWord "second-intro" (lexical "book_N")) (AttemptSeed 2)]
    invalidAttempt <- createAttempt "revision" (fixedTask article) conn learner (AttemptId "invalid-study") lessonRun 0
    void (left invalidAttempt)
    _ <- right =<< acknowledge "revision" conn learner lessonRun 0 "intro"
    duplicate <- right =<< acknowledge "revision" conn learner lessonRun 0 "intro"
    assertEqual "Duplicate introduction cannot advance the next introduction" 1 (runCursor duplicate)
    _ <- right =<< acknowledge "revision" conn learner lessonRun 1 "second-intro"
    let descriptionRun = RunId "description-run"
        descriptionAid = AttemptId "description-attempt"
        description = DescriptionData (PreparedPredication (GFExpr "PredA_Utt house_N red_A") "the house is red" "das Haus ist rot" "das Haus" "rot" "ein Haus" [])
    _ <- right =<< startRun "revision" conn learner descriptionRun "a1-de" (Guided "description") English [PlanEntry (AuthoredStep "describe" Nothing) (AttemptSeed 17)]
    fresh <- right =<< createAttempt "revision" (fixedTask description) conn learner descriptionAid descriptionRun 0
    assertEqual "A new description starts with an empty history" (Right (InteractionState [])) (parseEither parseState (attemptState fresh))
    prepared <- right =<< modifyAttempt "revision" (fixedTask description) conn learner descriptionAid (\attempt -> case attemptExercise attempt of
        DescriptionExercise generated before -> case Interaction.advanceEvent generated before
                (I.InteractionRecord (Json.millisecondTime now) English I.DemonstrateRemaining) of
            Right (Just ready) -> Right (DescriptionExercise generated ready)
            _ -> Left (BrokenInvariant "Fixture model was unavailable")
        _ -> Left (BrokenInvariant "Expected description fixture"))
    let finish = FinishDescription
    finished <- right =<< completeAttempt "revision" (fixedTask description) conn learner now descriptionAid finish (\_ _ -> Right (Complete GuidedPractice))
    assertEqual "Completion preserves the description history" (attemptState prepared) (attemptState finished)
    reopened <- right =<< createAttempt "revision" (fixedTask description) conn learner (AttemptId "ignored") descriptionRun 0
    assertEqual "Creating an attempt again returns its receipt after the cursor advances" finished reopened
    duplicateFinish <- right =<< completeAttempt "revision" (fixedTask description) conn learner now descriptionAid finish (\_ _ -> Left (BrokenInvariant "Must use the completion receipt"))
    assertEqual "Description completion receipt preserves state and feedback" duplicateFinish finished
    let matchingRun = RunId "matching-run"
        matchingAid = AttemptId "matching-attempt"
        matching = MatchData (MatchBoard [MatchPair "hello" "Hello" "Hej",MatchPair "bye" "Goodbye" "Hej då",MatchPair "thanks" "Thank you" "Tack"] ["thanks","hello","bye"])
        keys = ["hello","bye","thanks"]
        choose side key = completeAttempt "revision" (fixedTask matching) conn learner now matchingAid
            (MatchChoice side key) (evaluateSubmission NotChecked (MatchChoice side key))
        stateOf attempt = right (readMatchState keys (attemptState attempt))
    _ <- right =<< startRun "revision" conn learner matchingRun "a1-sv" (Guided "matching") English [PlanEntry (AuthoredStep "match" Nothing) (AttemptSeed 19)]
    _ <- right =<< createAttempt "revision" (fixedTask matching) conn learner matchingAid matchingRun 0
    invalid <- choose MatchLeft "unknown"
    void (left invalid)
    selected <- right =<< choose MatchRight "hello"
    selectedState <- stateOf selected
    assertEqual "Either column can be selected first" (Just (MatchRight,"hello")) (matchSelected selectedState)
    repeatedChoice <- right =<< choose MatchRight "hello"
    assertEqual "Retrying a selection is harmless" repeatedChoice selected
    wrong <- right =<< choose MatchLeft "bye"
    wrongState <- stateOf wrong
    assertEqual "A mismatch retains the first choice without awarding a pair (feedback)" MatchIncorrect (matchFeedback wrongState)
    assertEqual "A mismatch retains the first choice without awarding a pair (selection)" (Just (MatchRight,"hello")) (matchSelected wrongState)
    assertEqual "A mismatch retains the first choice without awarding a pair (pairs)" [] (matchCompleted wrongState)
    _ <- right =<< choose MatchLeft "hello"
    reloaded <- right =<< findAttempt "revision" (fixedTask matching) conn learner matchingAid
    reloadedState <- stateOf reloaded
    assertEqual "A matched pair survives reloading (pairs)" ["hello"] (matchCompleted reloadedState)
    assertEqual "A matched pair survives reloading (selection)" Nothing (matchSelected reloadedState)
    assertEqual "Reload retains both column orders and cue language (columns)" matching (attemptData reloaded)
    assertEqual "Reload retains both column orders and cue language (cue)" "en" (attemptCueTag reloaded)
    active <- right =<< findRun "revision" conn learner matchingRun
    assertEqual "Partial matching does not advance the run (status)" Active (runStatus active)
    assertEqual "Partial matching does not advance the run (cursor)" 0 (runCursor active)
    duplicatePair <- right =<< choose MatchLeft "hello"
    assertEqual "A late repeated click cannot unmatch a completed pair" reloaded duplicatePair
    _ <- right =<< choose MatchLeft "bye"
    _ <- right =<< choose MatchRight "bye"
    _ <- right =<< choose MatchLeft "thanks"
    allMatched <- right =<< choose MatchRight "thanks"
    allMatchedRetry <- right =<< choose MatchRight "thanks"
    assertEqual "The last pair completes once and preserves its receipt (retry)" allMatched allMatchedRetry
    assertEqual "The last pair completes once and preserves its receipt (evidence)" (Just GuidedPractice) (fmap resultEvidence (attemptResult allMatched))
    conflictingMatch <- choose MatchRight "bye"
    void (left conflictingMatch)
    completedMatching <- right =<< findRun "revision" conn learner matchingRun
    assertEqual "Matching completes the lesson after every pair" Completed (runStatus completedMatching)
    [SQL.Only afterMatching] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
    assertEqual "Guided matching never creates review events" 2 afterMatching
    let clozeRun = RunId "cloze-run"
        clozeAid = AttemptId "cloze-attempt"
        cloze = ClozeData (ClozeCard "the house is cold" "huset är" "kallt" "" ["kall","kallt"])
        answerCloze answer = completeAttempt "revision" (fixedTask cloze) conn learner now clozeAid
            (Answer answer) (evaluateSubmission NotChecked (Answer answer))
    _ <- right =<< startRun "revision" conn learner clozeRun "a1-sv" (Guided "cloze") English [PlanEntry (AuthoredStep "adjective" Nothing) (AttemptSeed 21)]
    clozeStart <- right =<< createAttempt "revision" (fixedTask cloze) conn learner clozeAid clozeRun 0
    assertEqual "Cloze audio cannot disclose the blank" Nothing (lookup "model" (availableSpeechParts (Set.singleton Swedish) Swedish clozeStart))
    SQL.execute_ conn "UPDATE attempts SET state='{\"choice\":\"kallt\"}' WHERE attempt_id='cloze-attempt'"
    findAttempt "revision" (fixedTask cloze) conn learner clozeAid >>= assertEqual "A correct cloze requires a receipt"
        (Left (BrokenInvariant "Pending cloze already has its answer"))
    SQL.execute_ conn "UPDATE attempts SET state='{\"choice\":null}' WHERE attempt_id='cloze-attempt'"
    _ <- right =<< answerCloze "kall"
    savedCloze <- right =<< findAttempt "revision" (fixedTask cloze) conn learner clozeAid
    choice <- right (readChoiceState ["kall","kallt"] (attemptState savedCloze))
    assertEqual "Incorrect cloze choice survives reload without completing (choice)" (Just "kall") choice
    assertEqual "Incorrect cloze choice survives reload without completing (result)" Nothing (attemptResult savedCloze)
    clozeResult <- right =<< answerCloze "kallt"
    clozeRetry <- right =<< answerCloze "kallt"
    columns <- SQL.query_ conn "SELECT name FROM pragma_table_info('attempts')" :: IO [SQL.Only Text]
    assertEqual "Cloze retries use a receipt and the frozen entry (retry)" clozeResult clozeRetry
    assertEqual "Cloze retries use a receipt and the frozen entry (columns)" [] (filter (\key -> SQL.Only key `elem` columns) ["feedback","task"])
    assertBool "Completed cloze offers model audio" (lookup "model" (availableSpeechParts (Set.singleton Swedish) Swedish clozeResult) /= Nothing)
    let assertBadReceipt = findAttempt "revision" (fixedTask article) conn learner aid >>=
            assertEqual "The saved choice, command and grade must agree" (Left (BrokenInvariant "Saved submission, evidence and exercise disagree"))
    SQL.execute conn "UPDATE attempts SET submission=? WHERE attempt_id=?" (encodeJson (submissionValue (Answer "das")), unAttemptId aid)
    assertBadReceipt
    SQL.execute conn "UPDATE attempts SET submission=?, evidence=json_set(evidence,'$.classification','achieved') WHERE attempt_id=?"
        (encodeJson (submissionValue payload), unAttemptId aid)
    assertBadReceipt
    right =<< initialize conn "changed-copy"
    archived <- activityAccess "changed-copy" conn learner (AttemptActivity clozeAid)
    assertEqual "A new serving revision archives terminal attempts" ArchivedActivity archived
    SQL.execute_ conn "INSERT INTO introductions VALUES ('learner','corrupt','invalid','now','lesson-run',0)"
    SQL.execute_ conn "INSERT INTO review_schedules SELECT learner_id,'corrupt','invalid',schedule FROM review_schedules LIMIT 1"
    invalidWord <- loadFacts conn learner "corrupt"
    invalidCard <- loadReviewDueTimes conn learner "corrupt"
    void (left invalidWord)
    void (left invalidCard)
    SQL.execute_ conn "UPDATE review_schedules SET schedule=json_set(schedule,'$.phase','invalid') WHERE course!='corrupt'"
    invalidPhase <- loadReviewDueTimes conn learner "a1-de"
    void (left invalidPhase)

checkSessionIdentity :: IO ()
checkSessionIdentity = withDatabase (DatabasePath ":memory:") $ \conn -> do
    right =<< initialize conn "revision"
    first <- getOrCreateSession conn Nothing
    resumed <- getOrCreateSession conn (Just (storedSessionId first))
    assertEqual "A returning cookie retains its session, CSRF token and learner" first resumed

    second <- getOrCreateSession conn (Just "unknown-cookie")
    assertBool "An unknown cookie gets a fresh session and learner (not the cookie)" (storedSessionId second /= "unknown-cookie")
    assertBool "An unknown cookie gets a fresh session and learner (session)" (storedSessionId second /= storedSessionId first)
    assertBool "An unknown cookie gets a fresh session and learner (learner)" (storedSessionLearnerId second /= storedSessionLearnerId first)

    SQL.execute_ conn "CREATE TRIGGER fail_session BEFORE INSERT ON browser_sessions BEGIN SELECT RAISE(ABORT, 'session insert fixture'); END"
    failed <- try @SQL.SQLError (getOrCreateSession conn Nothing)
    failure <- left failed
    assertBool "Session creation reached the failed insert" ("session insert fixture" `T.isInfixOf` SQL.sqlErrorDetails failure)
    [SQL.Only count] <- SQL.query_ conn "SELECT COUNT(*) FROM learners" :: IO [SQL.Only Int]
    assertEqual "A failed session insert rolls back its new learner" 2 count

checkCourseActivity :: IO ()
checkCourseActivity = withDatabase (DatabasePath ":memory:") $ \conn -> do
    let article = ArticleData (ArticleCard "Haus" ["der","das"] "das")
    right =<< initialize conn "revision"
    SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now'),('other','now','now')"
    let learner = "learner"
        cid = "a1-de"
        rid = RunId "activity-run"
        aid = AttemptId "activity-attempt"
        activity = right =<< loadCourseActivity conn learner
        stable action = do
            before <- activity
            value <- action
            after <- activity
            assertEqual "Reads, rejected actions and duplicates must not change activity" after before
            pure value
        submit time answer = completeAttempt "revision" (fixedTask article) conn learner time aid
            (Answer answer) (evaluateSubmission NotChecked (Answer answer))
    empty <- activity
    assertEqual "A fresh learner has no active courses" Map.empty empty
    _ <- right =<< startRun "revision" conn learner rid cid (Guided "lesson") English [PlanEntry (AuthoredStep "article" Nothing) (AttemptSeed 1)]
    started <- activity
    facts <- right =<< loadFacts conn learner cid
    assertBool "Starting a lesson activates a course at zero progress (active)" (Map.lookup cid started /= Nothing)
    assertEqual "Starting a lesson activates a course at zero progress (lessons)" [] (completedLessons facts)
    _ <- stable (findRun "revision" conn learner rid)
    _ <- stable (startRun "revision" conn learner rid cid (Guided "lesson") English [PlanEntry (AuthoredStep "article" Nothing) (AttemptSeed 1)])
    _ <- right =<< stable (createAttempt "revision" (fixedTask article) conn learner aid rid 0)
    otherRun <- findRun "revision" conn "other" rid
    otherAttempt <- findAttempt "revision" (fixedTask article) conn "other" aid
    void (left otherRun)
    void (left otherAttempt)
    SQL.execute_ conn "UPDATE course_activity SET last_activity_at='2000-01-01T00:00:00.000000Z'"
    first <- right (canonicalTimestampFromText "2001-01-01T00:00:00.000000Z")
    later <- right (canonicalTimestampFromText "2002-01-01T00:00:00.000000Z")
    _ <- right =<< submit first "der"
    pending <- activity
    assertEqual "An incorrect answer still counts as study activity" (Map.singleton cid first) pending
    _ <- right =<< stable (submit later "der")
    rejected <- stable (completeAttempt "revision" (fixedTask article) conn learner later aid (Answer "das") (\_ _ -> Left BadInput))
    void (left rejected)
    invalidEvidence <- stable (completeAttempt "revision" (fixedTask article) conn learner later aid (Answer "das") (\_ _ -> Right (Complete Unassessed)))
    void (left invalidEvidence)
    _ <- right =<< submit later "das"
    completed <- activity
    assertEqual "Lesson completion advances activity" (Map.singleton cid later) completed
    _ <- right =<< stable (submit first "das")
    other <- right =<< loadCourseActivity conn "other"
    assertEqual "Course activity belongs only to its learner" Map.empty other
    let introRun = RunId "intro-activity"
    _ <- right =<< startRun "revision" conn learner introRun cid (Guided "intro") English [PlanEntry (StudyWord "one" (lexical "house_N")) (AttemptSeed 2),PlanEntry (StudyWord "two" (lexical "book_N")) (AttemptSeed 3)]
    SQL.execute_ conn "UPDATE course_activity SET last_activity_at='2000-01-01T00:00:00.000000Z'"
    beforeIntro <- activity
    _ <- right =<< acknowledge "revision" conn learner introRun 0 "one"
    introduced <- activity
    assertBool "Introduction study records activity" (introduced /= beforeIntro)
    _ <- right =<< stable (acknowledge "revision" conn learner introRun 0 "one")
    _ <- stable (abandonRun "revision" conn learner introRun)
    abandoned <- activity
    assertBool "Abandoning a session does not erase a started course" (Map.member cid abandoned)

checkTeachingRollback :: IO ()
checkTeachingRollback = withDatabase (DatabasePath ":memory:") $ \conn -> do
    right =<< initialize conn "revision"
    SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    let learner = "learner"
        course = "course"
        checkId = RunId "check"
        teachingId = RunId "teaching"
        planLesson cid lesson _
            | cid == course && lesson == "lesson" = Right (English, [PlanEntry (AuthoredStep "task" Nothing) (AttemptSeed 2)])
            | otherwise = Left (BrokenInvariant "Unexpected teaching objective")
    check <- right =<< startRun "revision" conn learner checkId course (UnitCheck "unit") English
        [PlanEntry (CheckStep "unit" 0 "lesson" []) (AttemptSeed 1)]
    SQL.execute_ conn "CREATE TRIGGER fail_teaching AFTER UPDATE OF teaching_run ON runs BEGIN SELECT RAISE(ABORT, 'teaching receipt fixture'); END"
    outcome <- try @SQL.SQLError (learnFromCheck "revision" conn learner checkId 0 teachingId planLesson)
    failure <- left outcome
    assertBool "The transition reached the source receipt write" ("teaching receipt fixture" `T.isInfixOf` SQL.sqlErrorDetails failure)
    runs <- right =<< activeRuns "revision" conn learner course
    destination <- findRun "revision" conn learner teachingId
    assertEqual "A failed receipt write rolls back teaching creation and leaves the check active" [check] runs
    void (left destination)
