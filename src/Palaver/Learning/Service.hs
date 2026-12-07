module Palaver.Learning.Service (
    Learning (..), StepView (..), resolveEntry, courseFor, withStore, start, loadRun, introductionSpeech, acknowledge,
    getAttempt, runForAttempt, reveal, learnFromCheck, submitFrom, requestedInteraction, interactionAction, finishInteraction,
) where

import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language)
import Palaver.Exercise.Answer (answerFits)
import Palaver.Version.Activity (ActivityRevision)
import Palaver.Web.ErrorLog (logErrorReference)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
import Palaver.Interaction.Json (millisecondTime)
import Palaver.Interaction.Engine qualified as Interaction
import Palaver.Interaction.Types qualified as I
import Palaver.Types (AttemptId (..), LearnerId)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import Palaver.Content.Course
import Palaver.Content.Load
import Palaver.Content.Vocabulary
import Palaver.Db.Connection
import Palaver.Exercise.Attempt (freshAttemptSeed)
import Palaver.Exercise.Live
import Palaver.Exercise.Task
import Palaver.Exercise.Production
import Palaver.GF.Grammar
import Palaver.GF.Resources (registryGrammar, registryProfile)
import Palaver.GF.Types
import Palaver.Learning.Problem
import Palaver.Learning.Plan
import Palaver.Learning.Store qualified as Store
import Palaver.Learning.Task
import Palaver.Learning.Types
import Palaver.Random (freshId)
import Palaver.Speech.Service (SpeechText (..))

data Learning = Learning {learningRevision :: ActivityRevision, learningDb :: AppDb, learningContent :: LoadedContent}
data StepView = Introduction PresentedItem | Exercise Attempt | RunFinished
    deriving stock (Eq,Show)
courseFor :: Learning -> CourseId -> Either Problem CompiledCourse
courseFor learning key = maybe (Left MissingResource) Right (Map.lookup key (loadedCourses (learningContent learning)))
savedCourse :: Learning -> Run -> Either Text CompiledCourse
savedCourse learning run = do
    course <- maybe (Left "Missing course for a current run") Right (Map.lookup (runCourseId run) (loadedCourses (learningContent learning)))
    maybe (Left "Unsupported saved course language") Right (courseIn (runCue run) course)

resolveEntry :: Learning -> Store.TaskResolver
resolveEntry learning run entry = do
    course <- savedCourse learning run
    initialExercise (exerciseContext course run entry) <$> resolveTask course run entry

courseCue :: CompiledCourse -> Maybe Language -> Either Problem Language
courseCue course Nothing = Right (courseDefaultCue course)
courseCue course (Just cue)
    | courseSupportsCue course cue = Right cue
    | otherwise = Left ActivityConflict
withStore :: Learning -> (SQL.Connection -> IO a) -> IO a
withStore = withAppDb . learningDb
start :: Learning -> LearnerId -> CourseId -> Maybe Language -> RunKind -> IO (Either Problem (Maybe Run))
start learning learner cid preferred kind = runExceptT $ do
    course <- except (courseFor learning cid)
    case kind of
        Guided key | findLesson course key == Nothing -> throwE MissingResource
        UnitCheck key | all ((/= key) . unitId) (courseUnits course) -> throwE MissingResource
        _ -> pure ()
    selected <- case kind of
        ReviewOnly pool -> traverse (\key -> except (maybe (Left MissingResource) Right
            (Set.fromList . NE.toList <$> Map.lookup key (coursePools course)))) pool
        _ -> pure Nothing
    rid <- RunId <$> liftIO freshId
    seed <- liftIO freshAttemptSeed
    now <- liftIO getCurrentTime
    ExceptT $ withStore learning $ \conn -> runExceptT $ do
        existing <- ExceptT (Store.activeRun (learningRevision learning) conn learner cid kind)
        case existing of
            Just run -> pure (Just run)
            Nothing -> do
                cue <- except (courseCue course preferred)
                facts <- ExceptT (Store.loadFacts conn learner cid)
                let current = snd <$> coursePosition course facts
                    queue = reviewQueue now course cue facts selected <$> ExceptT (Store.loadReviewDueTimes conn learner cid)
                plan <- case kind of
                    Guided key -> case findLesson course key of
                        Just lesson | lessonAvailable course facts current key -> except (guidedPlan course cue facts lesson seed)
                        _ -> throwE ActivityConflict
                    UnitCheck key -> except (unitCheckPlan course cue facts key seed)
                    Vocabulary -> do
                        wordsDue <- vocabularyReviews course <$> queue
                        pure $ if null (dueReviews wordsDue) && null (firstReviews wordsDue)
                            then vocabularyStudyPlan course facts seed else selectReviews wordsDue seed
                    MixedPractice -> (\available -> mixedPracticePlan course cue facts available seed) <$> queue
                    ReviewOnly _ -> (`selectReviews` seed) <$> queue
                if null plan then pure Nothing else Just <$> ExceptT (Store.startRun (learningRevision learning) conn learner rid cid kind cue plan)

loadRun :: Learning -> LearnerId -> RunId -> IO (Either Problem (CompiledCourse,Run,StepView))
loadRun learning learner rid = runExceptT $ do
    (run,old) <- ExceptT (withStore learning (\conn -> Store.loadRunPosition (learningRevision learning) (resolveEntry learning) conn learner rid))
    course <- except (integrity (savedCourse learning run))
    view <- if runStatus run /= Active then pure RunFinished else do
        entry <- except (maybe (Left (BrokenInvariant "Missing current step")) Right (entryAt run (runCursor run)))
        case entryActivity entry of
            StudyWord _ ref -> Introduction <$> except (integrity (studyItem course ref >>= presentItem (runCue run)))
            _ -> Exercise <$> ensureAttempt run old
    pure (course,run,view)
  where
    ensureAttempt run old = case old of
            Just attempt -> pure attempt
            Nothing -> do
                aid <- AttemptId <$> liftIO freshId
                ExceptT (withStore learning (\conn -> Store.createAttempt (learningRevision learning) (resolveEntry learning) conn learner aid rid (runCursor run)))

studyItem :: CompiledCourse -> VocabId -> Either Text StudyItem
studyItem course ref = maybe (Left "Missing introduction item") Right (Map.lookup ref (courseVocabulary course))

introductionSpeech :: Learning -> LearnerId -> RunId -> Int -> StepId -> IO (Either Problem SpeechText)
introductionSpeech learning learner rid position sid = runExceptT $ do
    run <- ExceptT (withStore learning (\conn -> Store.findRun (learningRevision learning) conn learner rid))
    ref <- case entryActivity <$> entryAt run position of
        Just (StudyWord step item) | runStatus run == Active && runCursor run == position && sid == step -> pure item
        _ -> throwE ActivityConflict
    course <- except (integrity (savedCourse learning run))
    item <- except (integrity (studyItem course ref))
    pure (SpeechText (courseTarget course) (itemStudyForm item))

acknowledge :: Learning -> LearnerId -> RunId -> Int -> StepId -> IO (Either Problem Run)
acknowledge learning learner rid position sid = withStore learning (\conn -> Store.acknowledge (learningRevision learning) conn learner rid position sid)

getAttempt :: Learning -> LearnerId -> AttemptId -> IO (Either Problem (CompiledCourse,Run,Attempt))
getAttempt learning learner aid = runExceptT $ do
    (run,attempt) <- ExceptT (withStore learning (\conn -> Store.findRunAttempt (learningRevision learning) (resolveEntry learning) conn learner aid))
    course <- except (integrity (savedCourse learning run))
    pure (course,run,attempt)

runForAttempt :: Learning -> LearnerId -> Attempt -> IO (Either Problem (CompiledCourse,Run))
runForAttempt learning learner attempt = runExceptT $ do
    run <- ExceptT (withStore learning (\conn -> Store.findRun (learningRevision learning) conn learner (attemptRun attempt)))
    course <- except (integrity (savedCourse learning run))
    pure (course,run)

reveal :: Learning -> LearnerId -> AttemptId -> IO (Either Problem Attempt)
reveal learning learner aid = withStore learning (\conn -> Store.modifyAttempt (learningRevision learning) (resolveEntry learning) conn learner aid revealState)

learnFromCheck :: Learning -> LearnerId -> RunId -> Int -> Maybe Language -> IO (Either Problem Run)
learnFromCheck learning learner rid position preferred = do
    nextId <- RunId <$> freshId
    seed <- freshAttemptSeed
    withStore learning $ \conn -> Store.learnFromCheck (learningRevision learning) conn learner rid position nextId $ \cid key facts -> do
        course <- courseFor learning cid
        cue <- courseCue course preferred
        lesson <- maybe (Left (BrokenInvariant "A current unit check names an unknown lesson")) Right (findLesson course key)
        plan <- guidedPlan course cue facts lesson seed
        pure (cue,plan)

submitFrom :: Learning -> LearnerId -> CompiledCourse -> Attempt -> Submission -> IO (Either Problem Attempt)
submitFrom learning learner course attempt submission = runExceptT $ do
    let aid = attemptId attempt
    recognized <- case (attemptResult attempt,attemptData attempt,submission) of
        (Nothing,ProductionData ProductionCard{productionGrammar,productionExpression,productionAnswers},Answer answer)
            | answerFits answer && not (T.null (T.strip answer)) && not (isDisclosed (attemptExercise attempt)) -> do
            let registry = loadedRegistry (learningContent learning)
            grammar <- except (integrity (registryGrammar registry productionGrammar))
            checkedExpr <- except (integrity (checkExpression grammar productionExpression))
            targetProfile <- except (integrity (registryProfile registry productionGrammar (Natural (courseTarget course))))
            outcome <- liftIO (recognizeChecked grammar targetProfile checkedExpr (prepareProductionInput productionAnswers answer))
            case outcome of
                Left _ -> do
                    _ <- liftIO (logErrorReference "production-recognition" [("course",unCourseId (courseId course)),("expression",productionExpression)])
                    pure ProductionUnavailable
                Right result -> pure (ProductionRecognized result)
        _ -> pure NotChecked
    now <- liftIO getCurrentTime
    ExceptT (withStore learning (\conn -> Store.completeAttempt (learningRevision learning) (resolveEntry learning) conn learner now aid submission (evaluateSubmission recognized submission)))

-- A description command addressed to another kind of exercise is malformed.
requestedInteraction :: Attempt -> Either Problem (I.GeneratedInteraction, I.Runtime)
requestedInteraction attempt = case attemptExercise attempt of
    DescriptionExercise generated runtime -> Right (generated,runtime)
    _ -> Left BadInput

interactionAction :: Learning -> LearnerId -> AttemptId -> Int -> I.Action Text -> IO (Either Problem Attempt)
interactionAction learning learner aid expectedRevision action = runExceptT $ do
    (course,_,attempt) <- ExceptT (getAttempt learning learner aid)
    (generated,runtime) <- except (requestedInteraction attempt)
    except (admit generated runtime)
    event <- traverse (recognizeWhole course generated) action
    now <- liftIO getCurrentTime
    let record = I.InteractionRecord (millisecondTime now) (attemptCue attempt) event
    ExceptT $ withStore learning $ \conn -> Store.modifyAttempt (learningRevision learning) (resolveEntry learning) conn learner aid $ \current -> do
        (currentInteraction,currentRuntime) <- requestedInteraction current
        admit currentInteraction currentRuntime
        next <- integrity (Interaction.advanceEvent currentInteraction currentRuntime record)
        pure (DescriptionExercise currentInteraction (maybe currentRuntime id next))
  where
    admit generated runtime = do
        unless (expectedRevision == Interaction.revision runtime) (Left ActivityConflict)
        case Interaction.admitAction generated runtime action of
            Left Interaction.BlankAnswer -> Left MissingAnswer
            Left Interaction.UnavailableAction -> Left ActivityConflict
            Left Interaction.OverlongAnswer -> Left DescriptionAnswerTooLong
            Left Interaction.ShorterAnswerNeeded -> Left AnswerExceedsRoom
            Right () -> Right ()
    recognizeWhole course generated answer = do
        grammar <- except (integrity (registryGrammar (loadedRegistry (learningContent learning)) (courseGrammar course)))
        expression <- except (integrity (checkExpression grammar (unGFExpr (I.predicationExpr (I.interactionPredication generated)))))
        -- These sentences start with a definite common-noun subject, which GF
        -- writes in lowercase. Lowercase only the answer's first letter, so
        -- German nouns later in the sentence keep their capitals.
        let sentence = maybe (T.strip answer) T.strip (T.stripSuffix "." (T.strip answer))
            input = T.toLower (T.take 1 sentence) <> T.drop 1 sentence
        result <- liftIO (recognizeChecked grammar (courseTargetProfile course) expression input)
        observation <- case result of
            Left _ -> do
                _ <- liftIO (logErrorReference "description-recognition" [("course",unCourseId (courseId course)),("expression",checkedText expression)])
                pure I.WholeCheckUnavailable
            Right outcome -> pure $ case outcome of
                ExpectedTreeFound -> I.WholeTargetMatched
                OtherInterpretations -> I.WholeOtherInterpretations
                InputRejected IncompleteInput -> I.WholeIncomplete
                InputRejected FailedToParse -> I.WholeUnrecognized
                RecognitionLimited TreeLimit -> I.WholeTreeLimit
                RecognitionLimited TimeLimit -> I.WholeTimeLimit
        pure (answer, observation)

finishInteraction :: Learning -> LearnerId -> AttemptId -> IO (Either Problem Attempt)
finishInteraction learning learner aid = runExceptT $ do
    -- The frozen exercise kind decides the command before its saved result does.
    (_,_,addressed) <- ExceptT (getAttempt learning learner aid)
    _ <- except (requestedInteraction addressed)
    now <- liftIO getCurrentTime
    ExceptT $ withStore learning $ \conn -> Store.completeAttempt (learningRevision learning) (resolveEntry learning) conn learner now aid FinishDescription $ \_ current -> do
        (_,runtime) <- requestedInteraction current
        if Interaction.ready runtime then Right (Complete GuidedPractice) else Left ActivityConflict
