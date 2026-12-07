module Palaver.Exercise.Live (
    Exercise (..), initialExercise, decodeExercise, exerciseTask, exerciseStateValue,
    CommunicationState (..), CommunicationFeedback (..), communicationFeedbackCode, readChoiceState,
    isDisclosed, savedResponse, feedbackPending,
) where

import Control.Monad (unless)
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication.Material
import Palaver.Content.Story (Story)
import Palaver.Exercise.Match
import Palaver.Exercise.Production
import Palaver.Exercise.Story
import Palaver.Exercise.Task
import Palaver.Interaction.Types (InteractionContext, GeneratedInteraction (..), Runtime)
import Palaver.Interaction.Engine (initialRuntime, replayInteraction, runtimeState)
import Palaver.Interaction.Json (parseState, stateValue)
import Palaver.Types.Code (parseCodeFrom)

-- Immutable material and its own mutable state are paired at the store boundary.
data Exercise
    = CommunicationExercise CommunicationCard CommunicationState
    | StoryExercise Story StoryState
    | MeaningExercise MeaningCard Bool
    | MatchingExercise MatchBoard MatchState
    | ArticleExercise ArticleCard (Maybe Text)
    | ProductionExercise ProductionCard ProductionState
    | ClozeExercise ClozeCard (Maybe Text)
    | DescriptionExercise GeneratedInteraction Runtime
    | WritingExercise WritingCard
    deriving stock (Eq, Show)

data CommunicationFeedback = UnknownAnswer | EmptyAnswer | RetryAnswer ClassifiedOutcome
    deriving stock (Eq, Show)

data CommunicationState = CommunicationState
    { stateRevealed :: Bool, stateResponse :: Maybe Text, stateFeedback :: Maybe CommunicationFeedback } deriving stock (Eq, Show)
communicationFeedbackCode :: CommunicationFeedback -> Text
communicationFeedbackCode UnknownAnswer = "unknown"
communicationFeedbackCode EmptyAnswer = "empty"
communicationFeedbackCode (RetryAnswer outcome) = classificationText (outcomeClass outcome)

-- The feedback a saved response can carry. A retry names the prepared
-- outcome of that response, so its code is that outcome's classification.
responseFeedback :: Material -> Maybe Text -> [CommunicationFeedback]
responseFeedback material response =
    UnknownAnswer : EmptyAnswer : [RetryAnswer outcome | Just outcome <- [response >>= answerOutcome material]]

communicationStateValue :: CommunicationState -> Value
communicationStateValue state = object
    ["revealed" .= stateRevealed state,"response" .= stateResponse state,"feedback" .= fmap communicationFeedbackCode (stateFeedback state)]
readCommunicationState :: Material -> Value -> Either Text CommunicationState
readCommunicationState material = first T.pack . parseEither (withObject "CommunicationState" $ \o -> do
    response <- o .:? "response"
    feedback <- o .:? "feedback" >>= traverse (\code ->
        maybe (fail "Saved feedback does not belong to the saved response") pure
            (parseCodeFrom (responseFeedback material response) communicationFeedbackCode code))
    CommunicationState <$> o .: "revealed" <*> pure response <*> pure feedback)
choiceState :: Maybe Text -> Value
choiceState choice = object ["choice" .= choice]
readChoiceState :: [Text] -> Value -> Either Text (Maybe Text)
readChoiceState choices = first T.pack . parseEither (withObject "ChoiceState" $ \o -> do
    choice <- o .: "choice"
    unless (maybe True (`elem` choices) choice) (fail "Saved choice is outside this task")
    pure choice)

initialExercise :: InteractionContext -> TaskData -> Exercise
initialExercise context taskData = case taskData of
    CommunicationData card -> CommunicationExercise card (CommunicationState (materialAssessment (cardMaterial card) == Study) Nothing Nothing)
    StoryData story -> StoryExercise story emptyStoryState
    MeaningData card -> MeaningExercise card False
    MatchData board -> MatchingExercise board emptyMatchState
    ArticleData card -> ArticleExercise card Nothing
    ProductionData card -> ProductionExercise card emptyProductionState
    ClozeData card -> ClozeExercise card Nothing
    DescriptionData predication -> let generated = GeneratedInteraction context predication in DescriptionExercise generated (initialRuntime generated)
    WritingData card -> WritingExercise card

decodeExercise :: Exercise -> Value -> Either Text Exercise
decodeExercise initial value = case initial of
    CommunicationExercise card _ -> CommunicationExercise card <$> readCommunicationState (cardMaterial card) value
    StoryExercise story _ -> StoryExercise story <$> readStoryState story value
    MeaningExercise card _ -> MeaningExercise card <$> flag
    MatchingExercise board _ -> MatchingExercise board <$> readMatchState (map matchKey (matchPairs board)) value
    ArticleExercise card _ -> ArticleExercise card <$> readChoiceState (offeredArticles card) value
    ProductionExercise card _ -> ProductionExercise card <$> readProductionState value
    ClozeExercise card _ -> ClozeExercise card <$> readChoiceState (offeredForms card) value
    DescriptionExercise generated _ -> do
        history <- first T.pack (parseEither parseState value)
        DescriptionExercise generated <$> replayInteraction generated history
    WritingExercise card -> do
        revealed <- flag
        unless (not revealed) (Left "Writing does not support disclosure")
        pure (WritingExercise card)
  where flag = first T.pack (parseEither (withObject "Disclosure" (\o -> o .: "revealed")) value)

exerciseTask :: Exercise -> TaskData
exerciseTask exercise = case exercise of
    CommunicationExercise card _ -> CommunicationData card
    MeaningExercise card _ -> MeaningData card
    MatchingExercise card _ -> MatchData card
    ArticleExercise card _ -> ArticleData card
    ProductionExercise card _ -> ProductionData card
    ClozeExercise card _ -> ClozeData card
    WritingExercise card -> WritingData card
    StoryExercise story _ -> StoryData story
    DescriptionExercise generated _ -> DescriptionData (interactionPredication generated)

exerciseStateValue :: Exercise -> Value
exerciseStateValue exercise = case exercise of
    CommunicationExercise _ state -> communicationStateValue state
    StoryExercise _ state -> storyStateValue state
    MeaningExercise _ state -> disclosure state
    MatchingExercise _ state -> matchStateValue state
    ArticleExercise _ state -> choiceState state
    ProductionExercise _ state -> productionStateValue state
    ClozeExercise _ state -> choiceState state
    DescriptionExercise _ runtime -> stateValue (runtimeState runtime)
    WritingExercise{} -> disclosure False
  where disclosure shown = object ["revealed" .= shown]

isDisclosed :: Exercise -> Bool
isDisclosed (CommunicationExercise _ state) = stateRevealed state
isDisclosed (MeaningExercise _ shown) = shown
isDisclosed (ProductionExercise _ state) = productionRevealed state
isDisclosed _ = False

savedResponse :: Exercise -> Maybe Text
savedResponse (CommunicationExercise _ state) = stateResponse state
savedResponse _ = Nothing

feedbackPending :: Exercise -> Maybe CommunicationFeedback
feedbackPending (CommunicationExercise _ state) = stateFeedback state
feedbackPending _ = Nothing
