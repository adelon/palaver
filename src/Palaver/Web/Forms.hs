module Palaver.Web.Forms (
    authenticatedBody, decodeSubmission, decodeInteractionForm, preferenceLanguage, vocabularyItem,
    runPosition, addressedStep, reviewPool, speechPart, boundedDecimal,
) where

import Control.Monad.Catch (catch, throwM)
import Network.HTTP.Types (status413)
import Control.Monad (foldM, unless)
import Data.Bifunctor (first)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication.Material (Assessment (Recognition), materialAssessment)
import Palaver.Exercise.Answer (answerFits)
import Palaver.Exercise.Submission (Submission (..))
import Palaver.Exercise.Match (parseMatchSide)
import Palaver.Exercise.Story (StoryAction (..))
import Palaver.Exercise.Task
import Palaver.Learning.Rating (parseRating)
import Palaver.Exercise.Live (Exercise (..))
import Palaver.Exercise.Writing
import Palaver.Learning.Problem
import Palaver.Learning.Types
import Palaver.Content.Vocabulary (VocabId, parseVocabKey)
import Palaver.Interaction.Predication (textWithinBounds)
import Palaver.Interaction.Types (Action (..))
import Palaver.Web.InteractionAction
import Palaver.Language (Language, parseLanguage)
import Web.Twain qualified as W

type Fields = [(Text, Text)]

-- Twain 2.2 concatenates query, captures, cookies and body, in that order.
-- Removing the prefix by position preserves body values even when names collide.
authenticatedBody :: Text -> W.ResponderM (Either Problem Fields)
authenticatedBody token = acquire `catch` \err@(W.HttpError status _) ->
    if status == status413 then pure (Left BodyTooLarge) else throwM err
  where
    acquire = do
        allFields <- W.params
        query <- W.queryParams
        captures <- W.pathParams
        cookies <- W.cookieParams
        let body = drop (length query + length captures + length cookies) allFields
        pure $ do
            unless (length (nub (map fst body)) == length body) (Left BadInput)
            submitted <- field body "csrf"
            unless (submitted == token) (Left BadCsrf)
            pure body

field :: Fields -> Text -> Either Problem Text
field fields key = maybe (Left BadInput) Right (lookup key fields)

boundedDecimal :: Int -> Text -> Either Problem Int
boundedDecimal bound raw = do
    unless (not (T.null raw)) (Left BadInput)
    foldM digit 0 (T.unpack raw)
  where
    digit n char = do
        let value = fromEnum char - fromEnum '0'
        unless (char >= '0' && char <= '9' && value <= bound && n <= (bound - value) `div` 10) (Left BadInput)
        pure (n * 10 + value)

fieldsFor :: [Text] -> Fields -> Either Problem ()
fieldsFor names fields = unless (all ((`elem` ("csrf":names)) . fst) fields) (Left BadInput)

preferenceLanguage :: Fields -> Either Problem Language
preferenceLanguage fields = fieldsFor ["language"] fields >> field fields "language" >>= maybe (Left BadInput) Right . parseLanguage

vocabularyItem :: Fields -> Either Problem VocabId
vocabularyItem fields = field fields "item" >>= fromInput . parseVocabKey

runPosition :: Fields -> Either Problem Int
runPosition fields = fieldsFor ["position"] fields >> field fields "position" >>= boundedDecimal maxBound

addressedStep :: Fields -> Either Problem (Int, StepId)
addressedStep fields = do
    (,) <$> (field fields "position" >>= boundedDecimal maxBound) <*> (field fields "step" >>= fromInput . parseStepId)

reviewPool :: Fields -> Either Problem (Maybe Text)
reviewPool fields = fieldsFor ["pool"] fields >> pure (lookup "pool" fields)

speechPart :: Fields -> Text
speechPart fields = maybe "model" id (lookup "part" fields)

fromInput :: Either Text a -> Either Problem a
fromInput = first (const BadInput)

decodeSubmission :: Fields -> Run -> Attempt -> Either Problem Submission
decodeSubmission fields run attempt = do
    command <- decode
    fieldsFor (case command of
        Answer{} -> ["answer"]
        SelfRate{} -> ["rating"]
        MatchChoice{} -> ["side","item"]
        StorySubmission (ChooseStory _ _) -> ["beat","story-action","answer"]
        StorySubmission{} -> ["beat","story-action"]
        WritingResult{} -> ["outcome","totalMistakes","completion","rating"]
        _ -> ["completion"]) fields
    pure command
  where
    decode = case attemptExercise attempt of
        StoryExercise{} -> do
            index <- field fields "beat" >>= boundedDecimal maxBound
            action <- field fields "story-action"
            StorySubmission <$> case action of
                "choose" -> ChooseStory index <$> field fields "answer"
                "reveal" -> pure (RevealStory index)
                "continue" -> pure (ContinueStory index)
                _ -> Left BadInput
        CommunicationExercise (CommunicationCard _ material) _ -> case lookup "completion" fields of
            Just "unassessed" -> pure FinishUnassessed
            Just "assisted" -> pure FinishAssisted
            Just "study" -> pure FinishStudy
            Just _ -> Left BadInput
            Nothing -> case lookup "rating" fields of
                Just rating -> SelfRate <$> fromInput (parseRating rating)
                Nothing | materialAssessment material == Recognition -> Answer <$> field fields "answer"
                        | otherwise -> Answer . T.strip <$> boundedAnswer
        MeaningExercise{} -> SelfRate <$> (field fields "rating" >>= fromInput . parseRating)
        MatchingExercise{} -> MatchChoice <$> (field fields "side" >>= fromInput . parseMatchSide) <*> field fields "item"
        ProductionExercise{} -> case lookup "completion" fields of
            Just "assisted" -> pure FinishAssisted
            Just _ -> Left BadInput
            Nothing -> Answer <$> boundedAnswer
        WritingExercise{} -> do
            outcome <- field fields "outcome" >>= maybe (Left BadInput) pure . parseOutcome
            mistakes <- field fields "totalMistakes" >>= boundedDecimal 2147483647 >>= maybe (Left BadInput) pure . mistakeCount
            completion <- field fields "completion"
            let reviewed = isReviewAttempt run attempt
            unless (completion == completionTag reviewed) (Left BadInput)
            mode <- case (reviewed,lookup "rating" fields) of
                (False,Nothing) -> pure GuidedWriting
                (True,Just tag) -> RatedWriting <$> either (const (Left BadInput)) pure (parseRating tag)
                _ -> Left BadInput
            pure (WritingResult (WritingReport outcome mistakes mode))
        ArticleExercise{} -> answer
        ClozeExercise{} -> answer
        DescriptionExercise{} -> Left BadInput
    boundedAnswer = do
        raw <- field fields "answer"
        unless (answerFits raw) (Left AnswerTooLong)
        pure raw
    answer = Answer <$> field fields "answer"

decodeInteractionForm :: Fields -> Either Problem (Int, Action Text)
decodeInteractionForm fields = do
    unless (length (nub (map fst fields)) == length fields) (Left BadInput)
    fieldsFor ("stage" : "revision" : "action" : answerNames) fields
    stage <- field fields "stage"
    unless (stage == interactionStage) (Left BadInput)
    rawRevision <- field fields "revision"
    unless (T.length rawRevision <= 9) (Left BadInput)
    rev <- boundedDecimal 999999999 rawRevision
    unless (all (textWithinBounds . snd) (filter ((`elem` answerNames) . fst) fields)) (Left DescriptionAnswerTooLong)
    token <- field fields "action" >>= maybe (Left BadInput) Right . parseActionToken
    body <- case token of
        SubmitToken answer -> do
            raw <- field fields (answerFieldName answer)
            pure $ case answer of
                SlotField slot -> SubmitSlot slot raw
                WholeField -> SubmitWhole raw
        HintToken rule level -> Right (RevealHint rule level)
        ModelToken rule -> Right (Demonstrate rule)
        RemainingToken -> Right DemonstrateRemaining
    pure (rev, body)
  where answerNames = map answerFieldName answerFields
