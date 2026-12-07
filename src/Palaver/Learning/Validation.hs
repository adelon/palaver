module Palaver.Learning.Validation (validateAttempt, restoreResult) where

import Palaver.Interaction.Engine (ready)
import Palaver.Exercise.Answer (answerFits)
import Control.Monad (unless)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication.Material
import Palaver.Exercise.Task
import Palaver.Exercise.Live
import Palaver.Exercise.Match
import Palaver.Exercise.Production
import Palaver.Exercise.Story
import Palaver.Exercise.Submission
import Palaver.Exercise.Writing
import Palaver.Learning.Task (evaluateSubmission, gradeArticle)
import Palaver.Learning.Types

restoreResult :: Exercise -> Submission -> CompletionEvidence -> Either Text AttemptResult
restoreResult exercise command evidence = do
    feedback <- case (exercise,evidence) of
        (CommunicationExercise card _,AutomaticResponse answer classification) ->
            case answerOutcome (cardMaterial card) answer of
                Just outcome | outcomeClass outcome == classification -> Right (Just outcome)
                _ -> Left "Saved communication assessment disagrees with the prepared answer"
        _ -> Right Nothing
    pure (AttemptResult command evidence feedback)

validateAttempt :: Run -> Attempt -> Either Text ()
validateAttempt run attempt = do
    let reviewed = isReviewAttempt run attempt
        checking = isUnitCheck (runKind run)
        exercise = attemptExercise attempt
        completed = isJust (attemptResult attempt)
        ensure condition message = unless condition (Left message)
    case exercise of
        CommunicationExercise (CommunicationCard _ material) state -> do
            let mode = materialAssessment material
                response = stateResponse state
                feedback = stateFeedback state
            ensure (not checking || (mode == TypedRecall && not (stateRevealed state))) "Unit check includes assistance"
            ensure (mode /= Study || (not reviewed && stateRevealed state)) "Invalid study disclosure"
            ensure (maybe True (\text -> not (T.null (T.strip text)) && answerFits text) response) "Invalid saved answer"
            ensure (mode `notElem` [Study,MentalRecall] || (response == Nothing && feedback == Nothing)) "Recall mode cannot save a typed response"
            ensure (mode /= Recognition || maybe True (`elem` map fst (materialChoices material)) response) "Unadvertised saved recognition choice"
            ensure (stateRevealed state || feedback /= Nothing || response == Nothing) "Hidden saved response has no assessment"
            ensure (not (stateRevealed state && isJust feedback)) "Disclosed feedback still asks for a retry"
            ensure (case feedback of
                Just UnknownAnswer -> maybe False ((== Nothing) . classifyAnswer material) response
                Just EmptyAnswer -> response == Nothing
                Just (RetryAnswer c) -> not (reviewed || checking) && outcomeClass c /= Achieved && (response >>= answerOutcome material) == Just c
                Nothing -> True) "Invalid saved communication feedback"
        _ | checking -> Left "Unexpected unit-check exercise"
        MatchingExercise board state -> ensure (not reviewed && completed == (length (matchCompleted state) == length (matchPairs board))) "Invalid matching completion"
        StoryExercise story state -> ensure (not reviewed && completed == storyFinished story state) "Invalid story completion"
        MeaningExercise{} -> ensure reviewed "Meaning recall has no review binding"
        ProductionExercise _ state -> do
            ensure (not reviewed) "Production cannot have a review binding"
            ensure (completed || not (productionSucceeded state)) "Pending production already succeeded"
            validateProductionState state
        ArticleExercise card (Just selected) | not completed ->
            ensure (gradeArticle reviewed card selected == Right (Pending exercise)) "Pending article has a terminal selection"
        ArticleExercise{} -> pure ()
        ClozeExercise card selected -> do
            ensure (not reviewed) "Cloze cannot have a review binding"
            ensure (completed || selected /= Just (missingForm card)) "Pending cloze already has its answer"
        DescriptionExercise{} -> ensure (not reviewed) "Descriptions cannot have a review binding"
        WritingExercise{} -> pure ()
    case attemptResult attempt of
        Nothing -> pure ()
        Just (AttemptResult command evidence _) -> ensure (agrees run attempt command evidence)
            "Saved submission, evidence and exercise disagree"

agrees :: Run -> Attempt -> Submission -> CompletionEvidence -> Bool
agrees run attempt command evidence = case (attemptExercise attempt,command,evidence) of
    -- A completed communication attempt stores the exercise state from before the
    -- answer, so re-evaluating the saved answer must reproduce the saved evidence.
    -- Article attempts store the state after the answer (next case).
    (CommunicationExercise{},_,_) -> evaluateSubmission NotChecked command run attempt == Right (Complete evidence)
    (exercise@(ArticleExercise card _),Answer answer,_) ->
        gradeArticle reviewed card answer == Right (CompleteWithState exercise evidence)
    (ClozeExercise ClozeCard{missingForm=correct} selected,Answer answer,GuidedPractice) -> selected == Just correct && answer == correct
    (MatchingExercise _ state,MatchChoice _ key,GuidedPractice) -> not (null (matchCompleted state)) && take 1 (reverse (matchCompleted state)) == [key]
    (StoryExercise story state,StorySubmission (ContinueStory index),GuidedPractice) -> storyFinished story state && index + 1 == storyCursor state
    (ProductionExercise _ state,Answer answer,GuidedPractice) -> productionSucceeded state && productionDraft state == answer
    (ProductionExercise _ state,FinishAssisted,AssistedPractice) -> productionRevealed state
    (DescriptionExercise _ state,FinishDescription,GuidedPractice) -> ready state
    (WritingExercise{},WritingResult report,_) -> case writingRating (writingCompletion report) of
        Just rating -> reviewed && evidence == SelfAssessment rating
        Nothing -> not reviewed && evidence == GuidedPractice
    (MeaningExercise _ shown,SelfRate rating,SelfAssessment saved) -> shown && saved == rating
    _ -> False
  where reviewed = isReviewAttempt run attempt
