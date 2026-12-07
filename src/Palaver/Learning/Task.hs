module Palaver.Learning.Task (
    Submission (..), submissionValue, evaluateSubmission, gradeArticle,
    revealState, CommunicationFeedback (..),
) where

import Palaver.Exercise.Answer (answerFits)
import Palaver.Learning.Problem (Problem (..))
import Control.Monad (unless)
import Palaver.Exercise.Submission
import Palaver.Content.Communication.Material
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Exercise.Writing
import Palaver.Exercise.Task
import Palaver.Exercise.Live
import Palaver.Exercise.Match
import Palaver.Exercise.Production
import Palaver.Exercise.Story
import Palaver.Learning.Types

revealState :: Attempt -> Either Problem Exercise
revealState attempt = case attemptExercise attempt of
    CommunicationExercise _ state | stateRevealed state -> Left ActivityConflict
    CommunicationExercise card state -> Right (CommunicationExercise card state{stateRevealed=True,stateFeedback=Nothing})
    MeaningExercise card _ -> Right (MeaningExercise card True)
    ProductionExercise card state ->
        Right (ProductionExercise card (revealProduction state))
    _ -> Left BadInput

evaluateSubmission :: ProductionCheck -> Submission -> Run -> Attempt -> Either Problem AttemptDecision
evaluateSubmission recognized submission run attempt = case (attemptExercise attempt,submission) of
    (StoryExercise story state,StorySubmission action) -> do
        ensure (not reviewed) (BrokenInvariant "Stories can't be reviewed")
        next <- advanceStory story action state
        pure $ if storyFinished story next
            then CompleteWithState (StoryExercise story next) GuidedPractice
            else Pending (StoryExercise story next)
    (CommunicationExercise card@(CommunicationCard _ material) state,_) -> evaluateCommunication (CommunicationExercise card) material state submission run attempt
    (MeaningExercise _ disclosed,SelfRate rating) -> do
        ensure reviewed (BrokenInvariant "Meaning recall is only for reviews")
        ensure disclosed ActivityConflict
        Right (Complete (SelfAssessment rating))
    (ArticleExercise card _,Answer selected) -> gradeArticle reviewed card selected
    (MatchingExercise card@MatchBoard{matchPairs=pairs} state,MatchChoice side key) -> do
        ensure (not reviewed) (BrokenInvariant "Matching can't be reviewed")
        let keys = map matchKey pairs
        next <- chooseMatch keys side key state
        pure $ if length (matchCompleted next) == length keys
            then CompleteWithState (MatchingExercise card next) GuidedPractice
            else Pending (MatchingExercise card next)
    (ProductionExercise card@ProductionCard{productionAnswers=answers,productionOrthography=policy} state,Answer text) -> do
        ensure (not reviewed) (BrokenInvariant "Production can't be reviewed")
        ensure (not (productionRevealed state)) ActivityConflict
        next <- assessProduction policy answers recognized text state
        pure $ if productionSucceeded next
            then CompleteWithState (ProductionExercise card next) GuidedPractice
            else Pending (ProductionExercise card next)
    (ProductionExercise _ state,FinishAssisted) -> do
        ensure (not reviewed) (BrokenInvariant "Production cannot have a review binding")
        ensure (productionRevealed state) ActivityConflict
        Right (Complete AssistedPractice)
    (ClozeExercise card@ClozeCard{missingForm=correct,offeredForms=choices} _,Answer selected) -> do
        ensure (not reviewed) (BrokenInvariant "Cloze exercises can't be reviewed")
        ensure (selected `elem` choices) BadInput
        pure $ if selected == correct
            then CompleteWithState (ClozeExercise card (Just selected)) GuidedPractice
            else Pending (ClozeExercise card (Just selected))
    (WritingExercise{},WritingResult report) -> do
        let rating = writingRating (writingCompletion report)
        ensure (reviewed == isJust rating) BadInput
        Right (Complete (maybe GuidedPractice SelfAssessment rating))
    _ -> Left BadInput
  where reviewed = isReviewAttempt run attempt

gradeArticle :: Bool -> ArticleCard -> Text -> Either Problem AttemptDecision
gradeArticle reviewed card answer
    | answer `notElem` offeredArticles card = Left BadInput
    | reviewed = Right (CompleteWithState selected (AutomaticResponse answer (if correct then Achieved else Conflicting)))
    | correct = Right (CompleteWithState selected GuidedPractice)
    | otherwise = Right (Pending selected)
  where
    selected = ArticleExercise card (Just answer)
    correct = answer == correctArticle card

evaluateCommunication :: (CommunicationState -> Exercise) -> Material -> CommunicationState -> Submission -> Run -> Attempt -> Either Problem AttemptDecision
evaluateCommunication withState material state submission run attempt = do
    unless (not (isUnitCheck (runKind run)) || case submission of Answer{} -> True; _ -> False)
        (Left BadInput)
    let reviewed = isReviewAttempt run attempt
        revealed = stateRevealed state
        complete = Right . Complete
        pending answer message = Right (Pending (withState state
            {stateResponse=if T.null answer then Nothing else Just answer,stateFeedback=Just message}))
    case submission of
        Answer raw -> do
            ensure (materialAssessment material `notElem` [Study,MentalRecall]) BadInput
            ensure (not revealed) ActivityConflict
            ensure (answerFits raw) AnswerTooLong
            ensure (materialAssessment material /= Recognition || raw `elem` map fst (materialChoices material)) BadInput
            let answer = T.strip raw
            if T.null answer then pending answer EmptyAnswer else case answerOutcome material answer of
                Nothing | materialAssessment material == Recognition -> Left (BrokenInvariant "Offered choice has no assessment")
                Nothing -> pending answer UnknownAnswer
                Just outcome
                    | reviewed || isUnitCheck (runKind run) || outcomeClass outcome == Achieved -> complete (AutomaticResponse answer (outcomeClass outcome))
                    | otherwise -> pending answer (RetryAnswer outcome)
        SelfRate rating -> do
            ensure reviewed BadInput
            ensure revealed ActivityConflict
            case (materialAssessment material,stateResponse state) of
                (MentalRecall,_) -> complete (SelfAssessment rating)
                (TypedRecall,Just answer) -> complete (FallbackAssessment answer rating)
                _ -> Left ActivityConflict
        FinishAssisted -> do
            ensure (materialAssessment material /= Study) BadInput
            ensure revealed ActivityConflict
            if reviewed then do
                ensure (materialAssessment material == TypedRecall) BadInput
                ensure (stateResponse state == Nothing) ActivityConflict
                complete AssistedRecall
            else complete AssistedPractice
        FinishUnassessed -> do
            ensure reviewed BadInput
            complete Unassessed
        FinishStudy -> do
            ensure (not reviewed && materialAssessment material == Study) BadInput
            complete Studied
        _ -> Left BadInput

ensure :: Bool -> Problem -> Either Problem ()
ensure condition problem = unless condition (Left problem)
