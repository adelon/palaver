module Palaver.Learning.Types (
    module Palaver.Content.Id, RunId (..), RunKind (..), isUnitCheck, allowsRecall, RunStatus (..), ReviewBinding (..),
    PlannedActivity (..), PlanEntry (..), entryStep, entryBinding, entryCard, Run (..), entryAt,
    checkLessonAt, runCueTag, attemptCueTag, Attempt (..), attemptData, attemptState, isReviewAttempt, attemptSourceLesson, attemptSourceStep, entrySourceStep, AttemptResult (..),
    LearnerFacts (..), encodeJson, decodeJson, parseJson, planValue, parsePlan, CompletionEvidence (..),
    AttemptDecision (..), completionRating, completionValue, reviewSubmissionValue, parseCompletion,
) where

import Palaver.Json (encodeJson, decodeJson, parseJson)
import Control.Monad (unless)
import Palaver.Content.Id
import Palaver.Language (Language, languageTag)
import Data.Aeson
import Palaver.Exercise.Submission (Submission (..))
import Palaver.Exercise.Writing (WritingReport (..), WritingCompletion (..), mistakeTotal, outcomeTag)
import Palaver.Learning.Rating
import FSRS.Types (Rating (..))
import Palaver.Content.Communication.Material (Classification (..), ClassifiedOutcome, classificationText, parseClassification)
import Data.Aeson.Types (Pair, Parser)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Course (CardId (..), ReviewFamilyId (..), cardKey, parseCardKey)
import Palaver.Content.Vocabulary (VocabId, vocabKey, parseVocabKey)
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Live
import Palaver.Exercise.Task
import Palaver.Types (AttemptId, LearnerId)

newtype RunId = RunId {unRunId :: Text} deriving stock (Eq, Ord, Show)
data RunKind = Guided LessonId | Vocabulary | MixedPractice | ReviewOnly (Maybe Text) | UnitCheck UnitId
    deriving stock (Eq, Show)
isUnitCheck :: RunKind -> Bool
isUnitCheck UnitCheck{} = True
isUnitCheck _ = False
allowsRecall :: RunKind -> Bool
allowsRecall MixedPractice = True
allowsRecall ReviewOnly{} = True
allowsRecall Vocabulary = True
allowsRecall _ = False
data RunStatus = Active | Completed | Abandoned | NeedsPractice deriving stock (Eq, Show)
data ReviewBinding = VocabularyBinding CardId | ConstructionBinding ReviewFamilyId Int
    deriving stock (Eq, Show)
data PlannedActivity = AuthoredStep StepId (Maybe VocabId) | StudyWord StepId VocabId | RecallCard ReviewBinding
    | PracticeStep LessonId StepId
    | CheckStep UnitId Int LessonId [VocabId]
    deriving stock (Eq, Show)
data PlanEntry = PlanEntry {entryActivity :: PlannedActivity, entrySeed :: AttemptSeed}
    deriving stock (Eq, Show)
entryStep :: PlanEntry -> StepId
entryStep entry = case entryActivity entry of
    AuthoredStep step _ -> step
    StudyWord step _ -> step
    RecallCard binding -> StepId (cardKey (bindingCard binding))
    PracticeStep lesson step -> StepId ("practice:" <> unLessonId lesson <> ":" <> unStepId step)
    CheckStep unit index _ _ -> StepId ("check:" <> unUnitId unit <> ":" <> T.pack (show index))
entryBinding :: PlanEntry -> Maybe ReviewBinding
entryBinding entry = case entryActivity entry of RecallCard binding -> Just binding; _ -> Nothing
entryCard :: PlanEntry -> Maybe CardId
entryCard entry = bindingCard <$> entryBinding entry
bindingCard :: ReviewBinding -> CardId
bindingCard (VocabularyBinding card) = card
bindingCard (ConstructionBinding family _) = ConstructionRecall family

data Run = Run
    { runId :: RunId, runLearnerId :: LearnerId, runCourseId :: CourseId, runKind :: RunKind
    , runCue :: Language, runPlan :: [PlanEntry], runCursor :: Int, runStatus :: RunStatus
    } deriving stock (Eq, Show)

runCueTag :: Run -> Text
runCueTag = languageTag . runCue

attemptCueTag :: Attempt -> Text
attemptCueTag = languageTag . attemptCue

entryAt :: Run -> Int -> Maybe PlanEntry
entryAt run position = lookup position (zip [0..] (runPlan run))

checkLessonAt :: Run -> Int -> Maybe LessonId
checkLessonAt run position = case (runKind run, entryActivity <$> entryAt run position) of
    (UnitCheck unit, Just (CheckStep key _ lesson _)) | key == unit -> Just lesson
    _ -> Nothing

data Attempt = Attempt
    { attemptId :: AttemptId, attemptRun :: RunId, attemptPosition :: Int
    , attemptCue :: Language, attemptExercise :: Exercise
    , attemptResult :: Maybe AttemptResult
    } deriving stock (Eq, Show)

attemptData :: Attempt -> TaskData
attemptData = exerciseTask . attemptExercise

attemptState :: Attempt -> Value
attemptState = exerciseStateValue . attemptExercise

-- Decided by the plan entry, not the run kind: any run can mix review cards
-- with unscored practice.
isReviewAttempt :: Run -> Attempt -> Bool
isReviewAttempt run attempt = case entryAt run (attemptPosition attempt) of
    Just entry -> entryCard entry /= Nothing
    Nothing -> False

attemptSourceLesson :: Run -> Attempt -> Maybe LessonId
attemptSourceLesson run attempt = fst <$> attemptSourceStep run attempt

attemptSourceStep :: Run -> Attempt -> Maybe (LessonId,StepId)
attemptSourceStep run attempt = entryAt run (attemptPosition attempt) >>= entrySourceStep (runKind run)

entrySourceStep :: RunKind -> PlanEntry -> Maybe (LessonId,StepId)
entrySourceStep kind entry = case entryActivity entry of
    AuthoredStep sid _ | Guided lesson <- kind -> Just (lesson,sid)
    PracticeStep lesson sid -> Just (lesson,sid)
    CheckStep unit index lesson _ -> Just (lesson,StepId ("check:" <> unUnitId unit <> ":" <> T.pack (show index)))
    _ -> Nothing

data AttemptResult = AttemptResult
    { resultSubmission :: Submission, resultEvidence :: CompletionEvidence, resultOutcome :: Maybe ClassifiedOutcome }
    deriving stock (Eq, Show)

data LearnerFacts = LearnerFacts
    { introducedItems :: Set VocabId, completedLessons :: [LessonId]
    , placedUnits :: [UnitId] }
    deriving stock (Eq, Show)

planValue :: [PlanEntry] -> Value
planValue entries = object ["steps" .= map entry entries]
  where
    entry e = object (["seed" .= unAttemptSeed (entrySeed e)] <> case entryActivity e of
        AuthoredStep step item -> ["kind" .= ("lesson" :: Text),"step" .= step,"introduces" .= fmap vocabKey item]
        StudyWord step item -> ["kind" .= ("study" :: Text),"step" .= step,"item" .= vocabKey item]
        RecallCard binding -> ["kind" .= ("review" :: Text),"binding" .= bindingValue binding]
        PracticeStep lesson step -> ["kind" .= ("practice" :: Text),"lesson" .= lesson,"step" .= step]
        CheckStep unit index lesson items -> ["kind" .= ("check" :: Text),"unit" .= unit,"index" .= index,"lesson" .= lesson,"words" .= map vocabKey items])
    bindingValue (VocabularyBinding card) = object ["card" .= cardKey card]
    bindingValue (ConstructionBinding family index) = object ["card" .= cardKey (ConstructionRecall family),"caseIndex" .= index]
parsePlan :: Value -> Parser [PlanEntry]
parsePlan = withObject "run plan" $ \o -> do
    values <- o .: "steps"
    mapM (withObject "entry" $ \e -> do
        kind <- e .: "kind"
        activity <- case kind :: Text of
            "lesson" -> AuthoredStep <$> e .: "step" <*> (e .: "introduces" >>= traverse (either (fail . T.unpack) pure . parseVocabKey))
            "study" -> StudyWord <$> e .: "step" <*> (e .: "item" >>= either (fail . T.unpack) pure . parseVocabKey)
            "practice" -> PracticeStep <$> e .: "lesson" <*> e .: "step"
            "check" -> CheckStep <$> e .: "unit" <*> e .: "index" <*> e .: "lesson"
                <*> (e .: "words" >>= traverse (either (fail . T.unpack) pure . parseVocabKey))
            "review" -> RecallCard <$> (e .: "binding" >>= withObject "review binding" (\b -> do
                card <- b .: "card" >>= either (fail . T.unpack) pure . parseCardKey
                case card of
                    ConstructionRecall family -> do
                        index <- b .: "caseIndex"
                        if index >= 0 then pure (ConstructionBinding family index) else fail "Negative construction case index"
                    _ -> do
                        selected <- b .:? "caseIndex" :: Parser (Maybe Value)
                        if selected == Nothing then pure (VocabularyBinding card) else fail "Vocabulary card has a construction case"))
            _ -> fail "Unknown planned activity"
        PlanEntry activity . AttemptSeed <$> e .: "seed") values

data CompletionEvidence
    = AutomaticResponse Text Classification
    | SelfAssessment Rating
    | FallbackAssessment Text Rating
    | AssistedRecall
    | Unassessed
    | GuidedPractice
    | Studied
    | AssistedPractice
    deriving stock (Eq, Show)
data AttemptDecision = Pending Exercise | Complete CompletionEvidence | CompleteWithState Exercise CompletionEvidence
    deriving stock (Eq, Show)
completionRating :: CompletionEvidence -> Maybe Rating
completionRating (AutomaticResponse _ Achieved) = Just Good
completionRating AutomaticResponse{} = Just Again
completionRating (SelfAssessment rating) = Just rating
completionRating (FallbackAssessment _ rating) = Just rating
completionRating AssistedRecall = Just Again
completionRating _ = Nothing
completionValue :: CompletionEvidence -> Value
completionValue = object . completionFields

-- This versioned envelope belongs to durable review events. Only a scored
-- review can supply the corresponding request and evidence.
reviewSubmissionValue :: Submission -> CompletionEvidence -> Either Text Value
reviewSubmissionValue command evidence = case (command,evidence) of
    (Answer raw,AutomaticResponse answer classification) -> event
        (tag "answer" ["answer" .= raw])
        (tag "automatic" ["answer" .= answer,"classification" .= classificationText classification])
    (SelfRate rating,SelfAssessment saved) | saved == rating -> event
        (tag "rating" ["rating" .= ratingText rating]) (selfRated rating)
    (SelfRate rating,FallbackAssessment answer saved) | saved == rating -> event
        (tag "rating" ["rating" .= ratingText rating])
        (tag "fallback-self-assessed" ["answer" .= answer,"rating" .= ratingText rating])
    (FinishAssisted,AssistedRecall) -> event (tag "assisted" []) (tag "assisted" [])
    (WritingResult (WritingReport outcome count (RatedWriting rating)),SelfAssessment saved) | saved == rating -> event
        (tag "writing" ["outcome" .= outcomeTag outcome,"mistakes" .= mistakeTotal count,"rating" .= ratingText rating])
        (selfRated rating)
    _ -> Left "Review event has no matching scored request and evidence"
  where
    tag :: Text -> [Pair] -> [Pair]
    tag kind fields = "kind" .= kind : fields
    selfRated rating = tag "self-assessed" ["rating" .= ratingText rating]
    event request fields = Right (object ["request" .= object request,"evidence" .= object ("version" .= (1 :: Int) : fields)])

completionFields :: CompletionEvidence -> [Pair]
completionFields evidence = case evidence of
    AutomaticResponse answer classification -> ["kind" .= ("automatic" :: Text),"answer" .= answer,"classification" .= classificationText classification]
    SelfAssessment rating -> ["kind" .= ("self-assessed" :: Text),"rating" .= ratingText rating]
    FallbackAssessment answer rating -> ["kind" .= ("fallback-self-assessed" :: Text),"answer" .= answer,"rating" .= ratingText rating]
    AssistedRecall -> ["kind" .= ("assisted" :: Text)]
    Unassessed -> ["kind" .= ("unassessed" :: Text)]
    GuidedPractice -> ["kind" .= ("guided" :: Text)]
    Studied -> ["kind" .= ("studied" :: Text)]
    AssistedPractice -> ["kind" .= ("assisted-practice" :: Text)]

parseCompletion :: Value -> Parser CompletionEvidence
parseCompletion value = flip (withObject "CompletionEvidence") value $ \o -> do
    kind <- o .: "kind"
    evidence <- case kind :: Text of
        "automatic" -> AutomaticResponse <$> o .: "answer" <*> (o .: "classification" >>= parseClassification)
        "self-assessed" -> SelfAssessment <$> (o .: "rating" >>= rating)
        "fallback-self-assessed" -> FallbackAssessment <$> o .: "answer" <*> (o .: "rating" >>= rating)
        "assisted" -> pure AssistedRecall
        "unassessed" -> pure Unassessed
        "guided" -> pure GuidedPractice
        "studied" -> pure Studied
        "assisted-practice" -> pure AssistedPractice
        _ -> fail "Unknown completion evidence"
    unless (value == completionValue evidence) (fail "Unexpected completion evidence fields or version")
    pure evidence
  where
    rating = either (fail . T.unpack) pure . parseRating
