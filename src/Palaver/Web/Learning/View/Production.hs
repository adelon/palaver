module Palaver.Web.Learning.View.Production (productionPanel) where

import Control.Monad (forM_, when, unless)
import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Palaver.Content.Course
import Palaver.Content.Surface (promptSeparator)
import Palaver.Copy
import Palaver.Exercise.Task (ProductionCard (..))
import Palaver.Exercise.Production (productionSucceeded, ProductionComparison(OmitToken, WholeModel, ReplaceToken, InsertToken), ProductionFeedback(ProductionCheckFailed, ProductionWithMarks, ProductionRetry, ProductionEmpty, ProductionLimited), ProductionOutcome(ProductionAcceptedWithMarks, ProductionRetryRequired, ProductionAccepted), ProductionRetryReason(UnrecognizedAnswer, DifferentAnswer, UnfinishedAnswer), ProductionState(productionHistory, productionRevealed, productionDraft, productionFeedback), ProductionSubmission(productionOutcome, productionAnswer))
import Palaver.Learning.Types
import Palaver.Web.Html.Layout
import Palaver.Web.Learning.View.Controls (answerControl, hidden, button, postForm, exerciseForm)
import Palaver.Web.Routes

productionPanel :: Text -> CompiledCourse -> Run -> Attempt -> ProductionCard -> ProductionState -> Html ()
productionPanel csrf course run attempt card state = div_ [lang_ cueTag] $ do
    h1_ (toHtml (label (if completed then if productionSucceeded state then UiCorrect else UiPractised else UiTranslate)))
    p_ [id_ "production-prompt",class_ "production-source",lang_ cueTag] (toHtml prompt)
    if completed || productionRevealed state then do
        when (productionFeedback state == Just ProductionWithMarks) $ p_ (toHtml (label UiStandardSpelling))
        p_ ([class_ "production-answer",lang_ target] <> if completed then [] else [tabindexAttr_ "-1",data_ "focus-after-swap" ""]) (toHtml (T.intercalate " / " answers))
        unless (T.null (productionDraft state)) $ p_ $ do
            toHtml (label UiYourAnswer <> promptSeparator cue)
            span_ [lang_ target] (toHtml (productionDraft state))
        if completed then a_ [class_ "button",href_ (routePath (RunRoute (runId run))),data_ "focus-after-swap" ""] (toHtml (label UiContinue))
            else postForm csrf (routePath (AttemptSubmitRoute aid)) $ hidden "completion" "assisted" >> button (label UiContinueWithAnswer)
    else do
        div_ [class_ "production-form"] $ exerciseForm csrf (routePath (AttemptSubmitRoute aid)) $ do
            answerControl cue (courseTarget course) (productionDraft state)
                [ariaDescribedby_ ("production-prompt" <> if productionFeedback state /= Nothing then " exercise-feedback" else ""), autofocus_]
        forM_ (productionFeedback state) $ \feedback -> p_ [id_ "exercise-feedback",class_ "feedback feedback--neutral",roleAttr_ "status",ariaLive_ "polite"] $ case feedback of
            ProductionRetry reason comparison -> do
                toHtml (label (case reason of DifferentAnswer -> UiDifferentMeaning; UnfinishedAnswer -> UiFinishExpression; UnrecognizedAnswer -> UiOutsideCoverage))
                case comparison of
                    WholeModel -> mempty
                    ReplaceToken _ expected -> hint UiTryWord expected
                    InsertToken expected -> hint UiAddWord expected
                    OmitToken word -> hint UiRemoveWord word
            ProductionEmpty -> toHtml (label UiEmptyAnswer)
            ProductionLimited -> toHtml (label UiCheckLimited)
            ProductionCheckFailed -> toHtml (label UiCheckUnavailable)
            _ -> mempty
        exerciseForm csrf (routePath (AttemptRevealRoute aid)) $
            button_ [type_ "submit",class_ "exercise-secondary"] (toHtml (label UiShowAnswer))
        when (policy == AllowSwedishMarkOmission) $ details_ $ do
            summary_ (toHtml (label UiTypingHelp))
            p_ (toHtml (label UiSwedishMarks))
    unless (null (productionHistory state)) $ details_ [class_ "production-history"] $ do
        summary_ (toHtml (label UiPreviousAnswers))
        ol_ [class_ "production-history__list"] $ forM_ (productionHistory state) $ \entry ->
            li_ [class_ "production-history__item"] $ do
                span_ [class_ "production-history__answer",lang_ target] (toHtml (productionAnswer entry))
                span_ [class_ "production-history__state"] (toHtml (label (case productionOutcome entry of ProductionRetryRequired -> UiTryAgain; ProductionAccepted -> UiCorrect; ProductionAcceptedWithMarks -> UiStandardSpelling)))
  where
    ProductionCard{productionPrompt=prompt,productionAnswers=answers,productionOrthography=policy} = card
    cueTag = attemptCueTag attempt
    target = courseTargetTag course
    aid = attemptId attempt
    completed = attemptResult attempt /= Nothing
    cue = attemptCue attempt
    label = uiText cue
    hint key word = do
        toHtml (" " <> label key <> " ")
        strong_ [lang_ target] (toHtml word)
