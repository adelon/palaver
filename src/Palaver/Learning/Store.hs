module Palaver.Learning.Store (
    ActivityId (..), ActivityAccess (..), activityAccess, initialize, loadFacts, loadReviewDueTimes, loadCourseActivity, activeRuns, activeRun, findRun, startRun, learnFromCheck, abandonRun, acknowledge,
    TaskResolver, findAttempt, findRunAttempt, loadRunPosition, createAttempt, modifyAttempt, completeAttempt,
) where

import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
import Data.List (nub)
import Data.Maybe (listToMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import FSRS.Json
import FSRS.Scheduler (reviewCard)
import FSRS.Types
import Palaver.Content.Course (CardId, cardKey, parseCardKey)
import Palaver.Content.Vocabulary (VocabId, vocabKey, parseVocabKey)
import Palaver.Db.Timestamp (floorToMicroseconds)
import Palaver.Db.Connection (withImmediateTransactionEither)
import Palaver.Language (Language, languageTag, parseLanguage)
import Palaver.Types (AttemptId (..), LearnerId)
import Palaver.Learning.Validation (validateAttempt, restoreResult)
import Palaver.Exercise.Submission
import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE
import Palaver.Interaction.Json (maxStateBytes)
import Palaver.Learning.Rating (ratingText)
import Palaver.Exercise.Live
import Palaver.Learning.Problem
import Palaver.Learning.Types
import Palaver.Content.Communication.Material (Classification (Achieved))
import Palaver.Version.Activity (ActivityRevision)
import Palaver.Db.Migration (initialize)

loadCourseActivity :: SQL.Connection -> LearnerId -> IO (Either Problem (Map CourseId UTCTime))
loadCourseActivity conn learner = do
    rows <- SQL.query conn "SELECT course,last_activity_at FROM course_activity WHERE learner_id=?" (SQL.Only learner)
    pure (integrity $ Map.fromList <$> traverse (\(course,timestamp) -> (,) <$> parseCourseId course <*> canonicalTimestampFromText timestamp) rows)

currentLearningTimestamp :: ExceptT Problem IO Text
currentLearningTimestamp = liftIO getCurrentTime >>= except . integrity . canonicalTimestampText . floorToMicroseconds

recordActivity :: SQL.Connection -> LearnerId -> CourseId -> Text -> IO ()
recordActivity conn learner course timestamp =
    SQL.execute conn "INSERT INTO course_activity VALUES (?,?,?) ON CONFLICT(learner_id,course) DO UPDATE SET last_activity_at=MAX(last_activity_at,excluded.last_activity_at)" (learner,course,timestamp)

loadFacts :: SQL.Connection -> LearnerId -> CourseId -> IO (Either Problem LearnerFacts)
loadFacts conn learner course = runExceptT $ do
    let column query = map SQL.fromOnly <$> SQL.query conn query (learner,course)
    items <- liftIO (column "SELECT item FROM introductions WHERE learner_id=? AND course=?")
    introduced <- except (integrity $ Set.fromList <$> traverse parseVocabKey items)
    lessons <- liftIO (column "SELECT lesson FROM lesson_completions WHERE learner_id=? AND course=? ORDER BY rowid DESC")
    units <- liftIO (column "SELECT unit FROM unit_placements WHERE learner_id=? AND course=?")
    except (integrity (LearnerFacts introduced <$> traverse parseLessonId lessons <*> traverse parseUnitId units))

loadReviewDueTimes :: SQL.Connection -> LearnerId -> CourseId -> IO (Either Problem (Map CardId UTCTime))
loadReviewDueTimes conn learner course = do
    rows <- SQL.query conn "SELECT card,schedule FROM review_schedules WHERE learner_id=? AND course=?" (learner,course)
    pure (integrity $ Map.fromList <$> traverse decode rows)
  where decode (key,json) = (,) <$> parseCardKey key <*> (scheduleDueAt <$> cardScheduleFromJson json)

data ActivityId = RunActivity RunId | AttemptActivity AttemptId
data ActivityAccess = CurrentActivity Language | InvalidActivityCue | ArchivedActivity | MissingActivity deriving stock (Eq, Show)

activityAccess :: ActivityRevision -> SQL.Connection -> LearnerId -> ActivityId -> IO ActivityAccess
activityAccess revision conn learner ref = do
    let (source,key) = case ref of
            RunActivity rid -> (" FROM runs r WHERE r.run_id=?",unRunId rid)
            AttemptActivity aid -> (" FROM attempts a JOIN runs r ON r.run_id=a.run_id WHERE a.attempt_id=?",unAttemptId aid)
    rows <- SQL.query conn ("SELECT r.revision IS ?, CASE WHEN r.revision IS ? THEN r.cue END" <> source <> " AND r.learner_id=?") (revision,revision,key,learner)
    pure $ case rows of
        [(True,Just tag)] -> maybe InvalidActivityCue CurrentActivity (parseLanguage tag)
        [(True,Nothing)] -> InvalidActivityCue
        [(False,_)] -> ArchivedActivity
        _ -> MissingActivity

withCurrentActivity :: ActivityRevision -> SQL.Connection -> LearnerId -> ActivityId -> IO (Either Problem a) -> IO (Either Problem a)
withCurrentActivity revision conn learner ref readCurrent = do
    access <- activityAccess revision conn learner ref
    case access of
        CurrentActivity _ -> readCurrent
        InvalidActivityCue -> pure (Left (BrokenInvariant "Invalid current run cue"))
        ArchivedActivity -> pure (Left EndedActivity)
        MissingActivity -> pure (Left MissingResource)

type RunRow = (Text,LearnerId,Text,Text,Maybe Text,Text,Text,Int,Text)
parseRun :: RunRow -> Either Text Run
parseRun (rid,learner,course,kind,scope,cue,plan,cursor,status) = do
    cid <- parseCourseId course
    language <- maybe (Left "Invalid saved instruction language") Right (parseLanguage cue)
    parsedKind <- case (kind,scope) of
        ("guided",Just key) -> Guided <$> parseLessonId key
        ("unit-check",Just key) -> UnitCheck <$> parseUnitId key
        ("practice",Nothing) -> Right MixedPractice
        ("review",pool) -> Right (ReviewOnly pool)
        ("vocabulary",Nothing) -> Right Vocabulary
        _ -> Left "Invalid run kind"
    parsedStatus <- case status of
        "active" -> Right Active
        "completed" -> Right Completed
        "abandoned" -> Right Abandoned
        "needs-practice" -> Right NeedsPractice
        _ -> Left "Invalid run status"
    entries <- parseJson parsePlan plan
    unless (not (null entries) && cursor >= 0 && cursor <= length entries
        && length (nub (map entryStep entries)) == length entries) (Left "Invalid run plan or cursor")
    unless (all (validActivity parsedKind . entryActivity) entries) (Left "Invalid activity in run plan")
    let validCursor = case parsedStatus of
            Active -> cursor < length entries
            Completed -> cursor == length entries
            Abandoned -> True
            NeedsPractice -> isUnitCheck parsedKind && cursor > 0
    unless validCursor (Left "Run status disagrees with cursor")
    pure (Run (RunId rid) learner cid parsedKind language entries cursor parsedStatus)
  where
    validActivity Guided{} AuthoredStep{} = True
    validActivity Guided{} StudyWord{} = True
    validActivity Vocabulary StudyWord{} = True
    validActivity MixedPractice PracticeStep{} = True
    validActivity UnitCheck{} CheckStep{} = True
    validActivity activityKind RecallCard{} = allowsRecall activityKind
    validActivity _ _ = False
runColumns :: SQL.Query
runColumns = "SELECT run_id,learner_id,course,kind,scope,cue,plan,cursor,status FROM runs"
findRun :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> IO (Either Problem Run)
findRun revision conn learner rid = withCurrentActivity revision conn learner (RunActivity rid) $ do
    rows <- SQL.query conn (runColumns <> " WHERE run_id=? AND learner_id=?") (unRunId rid,learner)
    pure $ case rows of [row] -> integrity (parseRun row); _ -> Left MissingResource
activeRuns :: ActivityRevision -> SQL.Connection -> LearnerId -> CourseId -> IO (Either Problem [Run])
activeRuns revision conn learner course = do
    rows <- SQL.query conn (runColumns <> " WHERE learner_id=? AND course=? AND status='active' AND revision=? ORDER BY rowid") (learner,course,revision)
    pure (integrity (traverse parseRun rows))
activeRun :: ActivityRevision -> SQL.Connection -> LearnerId -> CourseId -> RunKind -> IO (Either Problem (Maybe Run))
activeRun revision conn learner course kind = do
    let (kindName,scope) = runKindColumns kind
    rows <- SQL.query conn (runColumns <> " WHERE learner_id=? AND course=? AND kind=? AND scope IS ? AND status='active' AND revision=?") (learner,course,kindName,scope,revision)
    pure $ case rows of [] -> Right Nothing; [row] -> Just <$> integrity (parseRun row); _ -> Left (BrokenInvariant "Multiple active runs")

runKindColumns :: RunKind -> (Text,Maybe Text)
runKindColumns (Guided key) = ("guided",Just (unLessonId key))
runKindColumns (UnitCheck key) = ("unit-check",Just (unUnitId key))
runKindColumns Vocabulary = ("vocabulary",Nothing)
runKindColumns MixedPractice = ("practice",Nothing)
runKindColumns (ReviewOnly pool) = ("review",pool)

startRun :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> CourseId -> RunKind -> Language -> [PlanEntry] -> IO (Either Problem Run)
startRun revision conn learner rid course kind cue entries = withImmediateTransactionEither conn $ runExceptT $
    resolveOrStartRun revision conn learner rid course kind (pure (cue,entries))

resolveOrStartRun :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> CourseId -> RunKind
    -> ExceptT Problem IO (Language,[PlanEntry]) -> ExceptT Problem IO Run
resolveOrStartRun revision conn learner rid course kind prepare = do
    existing <- ExceptT (activeRun revision conn learner course kind)
    case existing of
        Just run -> pure run
        Nothing -> do
            (cue,entries) <- prepare
            ensure (not (null entries))
            let (kindName,scope) = runKindColumns kind
            liftIO (SQL.execute conn "INSERT INTO runs(run_id,learner_id,course,kind,scope,cue,plan,revision) VALUES (?,?,?,?,?,?,?,?)"
                (unRunId rid,learner,course,kindName,scope,languageTag cue,encodeJson (planValue entries),revision))
            currentLearningTimestamp >>= liftIO . recordActivity conn learner course
            ExceptT (findRun revision conn learner rid)

-- Open the lesson behind the current check step, even ahead of the course
-- order. Its prerequisites still apply (planLesson checks them), and an active
-- run of that lesson is resumed rather than replaced.
learnFromCheck :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> Int -> RunId
    -> (CourseId -> LessonId -> LearnerFacts -> Either Problem (Language,[PlanEntry])) -> IO (Either Problem Run)
learnFromCheck revision conn learner checkId position newId planLesson = withImmediateTransactionEither conn $ runExceptT $ do
    check <- ExceptT (findRun revision conn learner checkId)
    lesson <- except (maybe (Left BadInput) Right (checkLessonAt check position))
    rows <- liftIO (SQL.query conn "SELECT teaching_run FROM runs WHERE run_id=?" (SQL.Only (unRunId checkId)))
    destination <- case rows of
        [SQL.Only saved] -> pure (RunId <$> saved)
        _ -> throwE (BrokenInvariant "Missing check run")
    let expectedPosition = case runStatus check of
            Active -> Just (runCursor check)
            NeedsPractice -> Just (runCursor check - 1)
            Abandoned -> runCursor check <$ destination
            Completed -> Nothing
    ensure (expectedPosition == Just position)
    case destination of
        Just rid -> ExceptT (findRun revision conn learner rid)
        Nothing -> do
            let course = runCourseId check
            teaching <- resolveOrStartRun revision conn learner newId course (Guided lesson) $ do
                facts <- ExceptT (loadFacts conn learner course)
                except (planLesson course lesson facts)
            liftIO (SQL.execute conn
                "UPDATE runs SET teaching_run=?,status=CASE WHEN status='active' THEN 'abandoned' ELSE status END WHERE run_id=?"
                (unRunId (runId teaching),unRunId checkId))
            pure teaching

abandonRun :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> IO ()
abandonRun revision conn learner rid = SQL.execute conn "UPDATE runs SET status='abandoned' WHERE run_id=? AND learner_id=? AND revision=? AND status='active'" (unRunId rid,learner,revision)

-- Idempotent: the client sends the position it acknowledges, so repeating the
-- request for an earlier step changes nothing.
acknowledge :: ActivityRevision -> SQL.Connection -> LearnerId -> RunId -> Int -> StepId -> IO (Either Problem Run)
acknowledge revision conn learner rid position step = withImmediateTransactionEither conn $ runExceptT $ do
    run <- ExceptT (findRun revision conn learner rid)
    entry <- except (maybe (Left BadInput) Right (entryAt run position))
    item <- case entryActivity entry of
        StudyWord address item | address == step -> pure item
        _ -> throwE ActivityConflict
    if position < runCursor run then pure run else do
        ensure (runStatus run == Active && position == runCursor run)
        timestamp <- currentLearningTimestamp
        liftIO (recordActivity conn learner (runCourseId run) timestamp)
        liftIO (introduce conn timestamp run position item)
        liftIO (advance conn run)
        ExceptT (findRun revision conn learner rid)
introduce :: SQL.Connection -> Text -> Run -> Int -> VocabId -> IO ()
introduce conn timestamp run position item =
    SQL.execute conn "INSERT OR IGNORE INTO introductions VALUES (?,?,?,?,?,?)"
        (runLearnerId run,runCourseId run,vocabKey item,timestamp,unRunId (runId run),position)

advance :: SQL.Connection -> Run -> IO ()
advance conn run = do
    let next = runCursor run + 1
        done = next == length (runPlan run)
    SQL.execute conn "UPDATE runs SET cursor=?, status=? WHERE run_id=?" (next,if done then "completed" else "active" :: Text,unRunId (runId run))
    case runKind run of
        Guided lesson | done -> SQL.execute conn "INSERT OR IGNORE INTO lesson_completions VALUES (?,?,?)" (runLearnerId run,runCourseId run,lesson)
        _ -> pure ()

type TaskResolver = Run -> PlanEntry -> Either Text Exercise

type AttemptRow = (Text,Text,Int,Text,Maybe Text,Maybe Text)

attemptColumns :: SQL.Query
attemptColumns = "SELECT a.attempt_id,a.run_id,a.position,a.state,a.submission,a.evidence FROM attempts a JOIN runs r ON r.run_id=a.run_id"

addressedTask :: TaskResolver -> Run -> Int -> Either Text Exercise
addressedTask resolve run position = do
    entry <- maybe (Left "Attempt is outside its run plan") Right (entryAt run position)
    resolve run entry

parseAttempt :: TaskResolver -> Run -> AttemptRow -> Either Text Attempt
parseAttempt resolve run (aid,rid,position,state,submission,evidence) = do
    parsedTask <- addressedTask resolve run position
    case parsedTask of
        DescriptionExercise{} -> unless (T.length state <= maxStateBytes && BS.length (TE.encodeUtf8 state) <= maxStateBytes)
            (Left "Description state exceeds its stored byte limit")
        _ -> pure ()
    exercise <- decodeJson state >>= decodeExercise parsedTask
    result <- case (submission,evidence) of
        (Nothing,Nothing) -> Right Nothing
        (Just payload,Just outcome) -> do
            evidence' <- parseJson parseCompletion outcome
            command <- parseJson parseSubmission payload
            Just <$> restoreResult exercise command evidence'
        _ -> Left "Incomplete saved result"
    let attempt = Attempt (AttemptId aid) (RunId rid) position (runCue run) exercise result
    validateAttempt run attempt
    pure attempt
findAttempt :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> AttemptId -> IO (Either Problem Attempt)
findAttempt revision resolve conn learner aid = fmap (fmap snd) (findRunAttempt revision resolve conn learner aid)

findRunAttempt :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> AttemptId -> IO (Either Problem (Run,Attempt))
findRunAttempt revision resolve conn learner aid = withCurrentActivity revision conn learner (AttemptActivity aid) $ do
    rows <- SQL.query conn
        "SELECT r.run_id,r.learner_id,r.course,r.kind,r.scope,r.cue,r.plan,r.cursor,r.status,a.attempt_id,a.run_id,a.position,a.state,a.submission,a.evidence FROM attempts a JOIN runs r ON r.run_id=a.run_id WHERE a.attempt_id=? AND r.learner_id=? AND r.revision=?"
        (unAttemptId aid,learner,revision)
    pure $ case rows of
        [runRow SQL.:. attemptRow] -> integrity $ do
            run <- parseRun runRow
            (run,) <$> parseAttempt resolve run attemptRow
        _ -> Left MissingResource

loadRunPosition :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> RunId -> IO (Either Problem (Run, Maybe Attempt))
loadRunPosition revision resolve conn learner rid = runExceptT $ do
    run <- ExceptT (findRun revision conn learner rid)
    attempt <- if runStatus run == Active then ExceptT (attemptAt resolve conn run (runCursor run)) else pure Nothing
    pure (run,attempt)

attemptAt :: TaskResolver -> SQL.Connection -> Run -> Int -> IO (Either Problem (Maybe Attempt))
attemptAt resolve conn run position = do
    rows <- SQL.query conn (attemptColumns <> " WHERE a.run_id=? AND a.position=? AND r.learner_id=?")
        (unRunId (runId run),position,runLearnerId run)
    pure $ case rows of
        [] -> Right Nothing
        [row] -> Just <$> integrity (parseAttempt resolve run row)
        _ -> Left (BrokenInvariant "Duplicate attempt")

createAttempt :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> AttemptId -> RunId -> Int -> IO (Either Problem Attempt)
createAttempt revision resolve conn learner aid rid position = withImmediateTransactionEither conn $ runExceptT $ do
    run <- ExceptT (findRun revision conn learner rid)
    old <- ExceptT (attemptAt resolve conn run position)
    case old of
        Just attempt -> pure attempt
        Nothing -> do
            ensure (runStatus run == Active && runCursor run == position)
            case entryActivity <$> entryAt run position of
                Just StudyWord{} -> throwE ActivityConflict
                _ -> pure ()
            exercise <- except (integrity (addressedTask resolve run position))
            liftIO (SQL.execute conn "INSERT INTO attempts(attempt_id,run_id,position,state) VALUES (?,?,?,?)"
                (unAttemptId aid,unRunId rid,position,encodeJson (exerciseStateValue exercise)))
            pure (Attempt aid rid position (runCue run) exercise Nothing)

modifyAttempt :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> AttemptId -> (Attempt -> Either Problem Exercise) -> IO (Either Problem Attempt)
modifyAttempt revision resolve conn learner aid change = withImmediateTransactionEither conn $ runExceptT $ do
    (run,attempt) <- ExceptT (findRunAttempt revision resolve conn learner aid)
    when (isUnitCheck (runKind run)) (throwE BadInput)
    ensure (attemptResult attempt == Nothing && runStatus run == Active && runCursor run == attemptPosition attempt)
    state <- except (change attempt)
    preserveTask attempt state
    let updated = attempt{attemptExercise=state}
    except (integrity (validateAttempt run updated))
    when (state /= attemptExercise attempt) (currentLearningTimestamp >>= liftIO . recordActivity conn learner (runCourseId run))
    liftIO (SQL.execute conn "UPDATE attempts SET state=? WHERE attempt_id=?" (encodeJson (exerciseStateValue state),unAttemptId aid))
    pure updated

preserveTask :: Attempt -> Exercise -> ExceptT Problem IO ()
preserveTask attempt changed = unless (exerciseTask changed == attemptData attempt)
    (throwE (BrokenInvariant "Transition changed the frozen exercise"))

-- evaluate is a callback so that it judges the attempt as read inside this
-- transaction, not a copy the caller read earlier.
completeAttempt :: ActivityRevision -> TaskResolver -> SQL.Connection -> LearnerId -> UTCTime -> AttemptId -> Submission
    -> (Run -> Attempt -> Either Problem AttemptDecision) -> IO (Either Problem Attempt)
completeAttempt revision resolve conn learner clockTime aid payload evaluate = withImmediateTransactionEither conn $ runExceptT $ do
    (run,attempt) <- ExceptT (findRunAttempt revision resolve conn learner aid)
    case attemptResult attempt of
        Just result -> ensure (resultSubmission result == payload) >> pure attempt
        Nothing -> do
            ensure (runStatus run == Active && runCursor run == attemptPosition attempt)
            entry <- except (maybe (Left (BrokenInvariant "Invalid saved step position")) Right (entryAt run (attemptPosition attempt)))
            decision <- except (evaluate run attempt)
            case decision of
                Pending state -> do
                    when (state /= attemptExercise attempt) $ do
                        timestamp <- actionTimestamp
                        liftIO (recordActivity conn learner (runCourseId run) timestamp)
                        saveState attempt state
                    let updated = attempt{attemptExercise=state}
                    except (integrity (validateAttempt run updated))
                    pure updated
                Complete evidence -> finish run entry attempt evidence
                CompleteWithState state evidence -> saveState attempt state >> finish run entry attempt{attemptExercise=state} evidence
  where
    now = floorToMicroseconds clockTime
    actionTimestamp = except (integrity (canonicalTimestampText now))
    saveState attempt state = preserveTask attempt state >> liftIO (SQL.execute conn "UPDATE attempts SET state=? WHERE attempt_id=?" (encodeJson (exerciseStateValue state),unAttemptId aid))
    finish run entry attempt evidence = do
            receipt <- except (integrity (restoreResult (attemptExercise attempt) payload evidence))
            let finished = attempt{attemptResult=Just receipt}
            except (integrity (validateAttempt run finished))
            timestamp <- actionTimestamp
            liftIO (recordActivity conn learner (runCourseId run) timestamp)
            case (runKind run,entryCard entry,completionRating evidence) of
                (UnitCheck _,Nothing,_) -> requireEvidence (case evidence of AutomaticResponse{} -> True; _ -> False)
                    "A unit check requires independent checked production"
                (kind,Just card,Just score) | allowsRecall kind -> do
                    rows <- liftIO (SQL.query conn "SELECT schedule FROM review_schedules WHERE learner_id=? AND course=? AND card=?" (learner,runCourseId run,cardKey card) :: IO [SQL.Only Text])
                    before <- case rows of [] -> pure (newCard now); [SQL.Only json] -> except (integrity (cardScheduleFromJson json)); _ -> throwE (BrokenInvariant "Multiple review schedules for one learner, course and card")
                    let config = palaverSchedulerConfigV1
                    scheduled <- except (either (Left . BrokenInvariant . T.pack . show) Right (reviewCard config now score before))
                    after <- except (integrity (cardScheduleToJson (scheduledReviewAfter scheduled)))
                    event <- except (integrity (reviewSubmissionValue payload evidence))
                    liftIO (SQL.execute conn "INSERT INTO review_events VALUES (?,?,?,?,?,?,?,?,?,?)"
                        (unAttemptId aid,learner,runCourseId run,cardKey card,encodeJson event,timestamp,ratingText score,SQL.fromOnly <$> listToMaybe rows,after,schedulerConfigIdText (schedulerConfigId config)))
                    liftIO (SQL.execute conn "INSERT INTO review_schedules VALUES (?,?,?,?) ON CONFLICT(learner_id,course,card) DO UPDATE SET schedule=excluded.schedule" (learner,runCourseId run,cardKey card,after))
                (kind,Just _,Nothing) | allowsRecall kind && evidence == Unassessed -> pure ()
                (_,Nothing,_) -> requireEvidence (case evidence of
                    GuidedPractice -> True
                    Studied -> True
                    AssistedPractice -> True
                    AutomaticResponse _ Achieved -> True
                    _ -> False) "Practice outside a review can't have a rating or skip a required task"
                _ -> throwE (BrokenInvariant "Task result does not match its review binding")
            case entryActivity entry of
                AuthoredStep _ (Just item) -> do
                    requireEvidence (evidence == Studied) "Vocabulary enrollment requires a completed study example"
                    liftIO (introduce conn timestamp run (runCursor run) item)
                _ -> pure ()
            liftIO (SQL.execute conn "UPDATE attempts SET submission=?,evidence=? WHERE attempt_id=?" (encodeJson (submissionValue payload),encodeJson (completionValue evidence),unAttemptId aid))
            case runKind run of
                UnitCheck unit -> finishCheck timestamp run unit evidence
                _ -> liftIO (advance conn run)
            pure finished
    -- Any answer other than Achieved ends the check. Input the grammar can't
    -- recognize stays Pending in the evaluator and never reaches this point.
    finishCheck timestamp run unit evidence = do
        let next = runCursor run + 1
            passed = case evidence of AutomaticResponse _ Achieved -> True; _ -> False
            done = next == length (runPlan run)
            status | not passed = "needs-practice"
                   | done = "completed"
                   | otherwise = "active" :: Text
        liftIO (SQL.execute conn "UPDATE runs SET cursor=?,status=? WHERE run_id=?" (next,status,unRunId (runId run)))
        when (passed && done) $ do
            liftIO (SQL.execute conn "INSERT OR IGNORE INTO unit_placements VALUES (?,?,?,?,?)" (learner,runCourseId run,unit,unRunId (runId run),timestamp))
            forM_ (zip [0::Int ..] (runPlan run)) $ \(position,entry) -> case entryActivity entry of
                CheckStep _ _ _ items -> liftIO (mapM_ (introduce conn timestamp run position) items)
                _ -> throwE (BrokenInvariant "Invalid unit check enrollment")
ensure :: Bool -> ExceptT Problem IO ()
ensure yes = unless yes (throwE ActivityConflict)

requireEvidence :: Bool -> Text -> ExceptT Problem IO ()
requireEvidence yes detail = unless yes (throwE (BrokenInvariant detail))
