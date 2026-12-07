module Palaver.Web.Learning.View.Exercise (attemptPanel) where

import Control.Monad (forM_, when, unless)
import Data.List (find)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import FSRS.Types (Rating(..))
import Lucid
import Lucid.Base (makeAttributes)
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Surface (promptSeparator)
import Palaver.Copy
import Palaver.Learning.Rating (ratingText)
import Palaver.Exercise.Live
import Palaver.Exercise.Task
import Palaver.Exercise.Writing (completionTag, outcomeTag, writingRating, MistakeCount(mistakeTotal), WritingOutcome(AnswerRevealed, QuizCompleted), WritingReport(writingCompletion, writingOutcome, writingMistakes))
import Palaver.Interaction.Engine (ready)
import Palaver.Interaction.Types (interactionPredication, predicationSentence)
import Palaver.Language (Language)
import Palaver.Learning.Task (Submission(WritingResult))
import Palaver.Learning.Types
import Palaver.Speech.Plan (availableSpeechParts)
import Palaver.Speech.Service (SpeechText(..))
import Palaver.Types (AttemptId(..))
import Palaver.Web.Html.Interaction (renderInteraction)
import Palaver.Web.Html.Layout
import Palaver.Web.Html.Speech (renderSpeechPartControl)
import Palaver.Web.Html.Story (renderStory)
import Palaver.Web.Learning.View.Controls (answerControl, hidden, button, postForm, exerciseForm, ratingLabel)
import Palaver.Web.Learning.View.Matching (matchingPanel)
import Palaver.Web.Learning.View.Material (communicationMaterial)
import Palaver.Web.Learning.View.Production (productionPanel)
import Palaver.Web.Learning.View.Reference (lessonHelpPanel)
import Palaver.Web.Learning.View.Writing (scriptAttr, writingPanel)
import Palaver.Web.Routes

attemptPanel :: Set Language -> Text -> CompiledCourse -> Run -> Attempt -> Maybe UiMessage -> Html ()
attemptPanel supported csrf course run attempt errorMessage = div_ [id_ "exercise",class_ classes] $ do
    case attemptData attempt of
        StoryData{} -> mempty
        _ -> p_ [class_ "lesson-progress"] (toHtml (uiText cue (UiStepProgress (attemptPosition attempt + 1) (length (runPlan run)))))
    forM_ errorMessage (p_ [roleAttr_ "alert",tabindexAttr_ "-1",data_ "focus-after-swap" ""] . toHtml . uiText cue)
    case attemptData attempt of
        StoryData{} -> mempty
        CommunicationData{} -> mempty
        _ -> forM_ speech $ \(part,_) -> renderSpeechPartControl cue (attemptId attempt) csrf part (uiText cue UiListen)
    case attemptResult attempt of
        Just _ | StoryExercise story state <- attemptExercise attempt -> storyPanel story state
        Just _ | ProductionExercise card state <- attemptExercise attempt ->
            productionPanel csrf course run attempt card state
        Just _ | MatchData{} <- attemptData attempt -> div_ [lang_ (attemptCueTag attempt)] $ do
            h1_ [id_ "exercise-feedback"] (toHtml (uiText cue UiMatchComplete))
            a_ [class_ "button",href_ (routePath (RunRoute (runId run))),ariaDescribedby_ "exercise-feedback",data_ "focus-after-swap" ""] (toHtml (uiText cue UiContinue))
        Just result -> do
            let answerLine :: Text -> Html ()
                answerLine text = p_ [id_ "exercise-feedback",lang_ (courseTargetTag course),roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] (toHtml text)
            case resultOutcome result of
                Just (ClassifiedOutcome Achieved feedback) ->
                    h1_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite"]
                        (toHtml (feedbackText feedback))
                _ -> h1_ (toHtml (uiText cue (case resultEvidence result of
                    AutomaticResponse _ Achieved -> UiCorrect
                    AutomaticResponse _ Conflicting -> UiIncorrect
                    AutomaticResponse _ AppropriateAlternative | checking -> UiCheckNeedsPractice
                    AssistedPractice -> UiPractisedWithHelp
                    AssistedRecall -> UiPractisedWithHelp
                    Unassessed -> UiReviewSkipped
                    _ -> UiPractised)))
            case attemptExercise attempt of
                CommunicationExercise (CommunicationCard _ material) state -> do
                    case resultOutcome result of
                        Just (ClassifiedOutcome classification feedback) | classification /= Achieved ->
                            p_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite"] (toHtml (feedbackText feedback))
                        _ -> mempty
                    let answer = case resultEvidence result of
                            AutomaticResponse response _ -> Just response
                            FallbackAssessment response _ -> Just response
                            _ -> stateResponse state
                    when (materialAssessment material == TypedRecall) $ forM_ answer $ \response ->
                        when (response /= partText (materialModel material)) $ p_ [class_ "submitted-answer"] $ do
                            toHtml (uiText cue UiYourAnswer <> promptSeparator cue)
                            span_ [lang_ (courseTargetTag course)] (toHtml response)
                WritingExercise WritingCard{scriptCharacter=character} -> case resultSubmission result of
                    WritingResult report -> div_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] $ do
                        p_ [lang_ (courseTargetTag course)] (toHtml character)
                        p_ (toHtml (uiText cue (case writingOutcome report of QuizCompleted -> UiScriptCompleted; AnswerRevealed -> UiScriptRevealed)))
                        p_ (toHtml (uiText cue (UiScriptMistakes (Strokes (mistakeTotal (writingMistakes report))))))
                    _ -> p_ [roleAttr_ "alert"] (toHtml (uiText cue UiActionUnavailable))
                ArticleExercise ArticleCard{articleNoun=noun,correctArticle=correct} _ -> div_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] $ do
                    p_ (toHtml (uiText cue (case resultEvidence result of AutomaticResponse _ Conflicting -> UiIncorrect; _ -> UiCorrect)))
                    p_ [lang_ (courseTargetTag course)] (toHtml (correct <> " " <> noun))
                MeaningExercise card _ -> answerLine (T.intercalate " / " (meaningAnswers card))
                ClozeExercise card _ -> answerLine (T.unwords (filter (not . T.null) [precedingWords card,missingForm card,followingWords card]))
                DescriptionExercise generated _ -> answerLine (predicationSentence (interactionPredication generated))
                MatchingExercise{} -> mempty
            case attemptData attempt of
                CommunicationData (CommunicationCard _ material) -> unless checking $
                    div_ [lang_ (attemptCueTag attempt)] (communicationMaterial cue partSpeech True material)
                WritingData{} | WritingResult report <- resultSubmission result -> div_
                    [ scriptAttr "attempt" (unAttemptId (attemptId attempt)), scriptAttr "completed" "true"
                    , scriptAttr "completion" (completionTag reviewed), scriptAttr "outcome" (outcomeTag (writingOutcome report))
                    , scriptAttr "mistakes" (T.pack (show (mistakeTotal (writingMistakes report))))
                    , scriptAttr "rating" (maybe "" ratingText (writingRating (writingCompletion report))) ] mempty
                _ -> mempty
            a_ [class_ "button",href_ (routePath (RunRoute (runId run))),data_ "focus-after-swap" ""] (toHtml (uiText cue UiContinue))
        Nothing | runStatus run /= Active -> do
            h1_ (toHtml (uiText cue UiSessionEnded))
            a_ [href_ (routePath (CourseRoute (courseId course)))] (toHtml (uiText cue UiBackToCourse))
        Nothing -> renderTask
    unless checking $ forM_ (attemptSourceLesson run attempt) $ \lesson ->
        lessonHelpPanel (attemptCue attempt) course lesson (if attemptResult attempt == Nothing then helpId <$> note else Nothing)
  where
    classes = case attemptData attempt of
        CommunicationData{} -> "exercise exercise--communication"
        _ -> "exercise"
    checking = isUnitCheck (runKind run)
    cue = attemptCue attempt
    reviewed = isReviewAttempt run attempt
    aid = attemptId attempt
    note = do
        (key,sid) <- attemptSourceStep run attempt
        lesson <- findLesson course key
        find (elem sid . helpSteps) (lessonHelp lesson)
    submit = exerciseForm csrf (routePath (AttemptSubmitRoute aid))
    speech = availableSpeechParts supported (courseTarget course) attempt
    partSpeech part = forM_ (lookup part speech) $ \spoken ->
        renderSpeechPartControl cue (attemptId attempt) csrf part
            (uiText cue UiListen <> " · " <> languageName cue (speechLanguage spoken))
    storyPanel story state = renderStory cue story state submit (\index -> do
            let part = "beat:" <> T.pack (show index)
            when (part `elem` map fst speech) (renderSpeechPartControl cue (attemptId attempt) csrf part (uiText cue UiListen))) (routePath (RunRoute (runId run)))
    renderTask = case attemptExercise attempt of
        StoryExercise story state -> storyPanel story state
        CommunicationExercise (CommunicationCard _ material) state -> do
            h1_ (toHtml (materialInstruction material))
            forM_ note $ \key ->
                p_ [class_ "lesson-note",lang_ (attemptCueTag attempt)] (toHtml (helpText key))
            let revealed = stateRevealed state
                saved = stateResponse state
                mode = materialAssessment material
                action kind primary label = (if not reviewed then postForm csrf (routePath (AttemptSubmitRoute aid)) else submit) $ do
                    hidden "completion" kind
                    button_ [type_ "submit",class_ (if primary then "button" else "exercise-secondary")] (toHtml label)
            div_ [lang_ (attemptCueTag attempt)] (communicationMaterial cue partSpeech revealed material)
            forM_ (stateFeedback state) $ \feedback -> p_ [id_ "exercise-feedback",class_ "communication-feedback",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1"] $ toHtml $ case feedback of
                EmptyAnswer -> uiText cue UiEmptyAnswer
                UnknownAnswer -> uiText cue (if checking then UiUnitCheckUnknown else UiOutsideCoverage)
                RetryAnswer outcome -> feedbackText (outcomeFeedback outcome) <> " " <> uiText cue UiTryAgainSentence
            if revealed then do
                forM_ saved $ \answer -> p_ $ do toHtml (uiText cue UiYourAnswer <> promptSeparator cue); span_ [lang_ (courseTargetTag course)] (toHtml answer)
                when reviewed $ case mode of
                    Study -> mempty
                    MentalRecall -> submit (ratingButtons UiRecallRating)
                    TypedRecall | saved /= Nothing -> submit (ratingButtons UiRateSavedResponse)
                    TypedRecall -> action "assisted" True (uiText cue UiAssistedAgain)
                    Recognition -> mempty
            else case mode of
                Study -> mempty
                MentalRecall -> mempty
                TypedRecall -> div_ [class_ "production-form"] $ submit $ do
                    answerControl cue (courseTarget course) (maybe "" id saved)
                        [ariaDescribedby_ "exercise-feedback" | stateFeedback state /= Nothing]
                Recognition -> submit $ fieldset_ $ do
                    legend_ [class_ "visually-hidden"] (toHtml (materialInstruction material))
                    forM_ (materialChoices material) $ \(value,label) -> button_ [type_ "submit",name_ "answer",value_ value,class_ "button button-secondary"] (toHtml label)
            if checking then div_ [class_ "communication-actions"] $
                postForm csrf (routePath (RunLearnRoute (runId run))) $ do
                    hidden "position" (T.pack (show (attemptPosition attempt)))
                    button_ [type_ "submit",class_ "exercise-secondary"] (toHtml (uiText cue UiLeaveCheckAndLearn))
              else div_ [class_ "communication-actions"] $ do
                unless revealed $ exerciseForm csrf (routePath (AttemptRevealRoute aid)) $
                    button_ [type_ "submit",class_ (if mode == MentalRecall then "button" else "exercise-secondary")] (toHtml (uiText cue UiShowAnswer))
                if reviewed then action "unassessed" False (uiText cue UiSkipReview)
                    else if mode == Study then action "study" True (uiText cue UiContinue)
                    else when revealed (action "assisted" True (uiText cue UiContinueWithAnswer))
        MeaningExercise MeaningCard{meaningPrompt=prompt,meaningAnswers=answers,meaningPronunciation=pronunciation} revealed -> do
            h1_ (toHtml (uiText cue UiRecallMeaning))
            p_ [class_ "production-source",lang_ (attemptCueTag attempt)] (toHtml prompt)
            if revealed then do
                p_ [lang_ (courseTargetTag course)] (toHtml (T.intercalate " / " answers))
                forM_ pronunciation (p_ [pinyinLang_] . toHtml)
                submit (ratingButtons UiRecallRating)
            else exerciseForm csrf (routePath (AttemptRevealRoute aid)) (button (uiText cue UiShowAnswer))
        ArticleExercise ArticleCard{articleNoun=noun,offeredArticles=choices} selected -> do
            h1_ (toHtml (uiText cue UiChooseArticle))
            p_ [class_ "production-source",lang_ (courseTargetTag course)] (toHtml ("___ " <> noun))
            submit $ forM_ choices $ \choice -> button_ [type_ "submit",name_ "answer",value_ choice,class_ "button button-secondary",makeAttributes "aria-pressed" (if Just choice == selected then "true" else "false")] (toHtml choice)
            forM_ selected $ \_ -> p_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] (toHtml (uiText cue UiArticleRetry))
        MatchingExercise board state -> matchingPanel csrf aid (attemptCue attempt) (courseTarget course) board state
        ClozeExercise ClozeCard{clozePrompt=prompt,precedingWords=before,followingWords=after,offeredForms=choices} selected -> div_ [lang_ (attemptCueTag attempt)] $ do
            h1_ (toHtml (uiText cue UiClozeTitle))
            p_ [class_ "cloze-prompt"] (toHtml prompt)
            p_ [class_ "cloze-sentence",lang_ (courseTargetTag course)] $ do
                toHtml before
                " "
                span_ [class_ "cloze-blank"] "___"
                " "
                toHtml after
            submit $ fieldset_ $ do
                legend_ [class_ "visually-hidden"] (toHtml (uiText cue UiClozeChoices))
                div_ [class_ "cloze-choices"] $ forM_ (zip [1 :: Int ..] choices) $ \(index,choice) ->
                    button_ [type_ "submit",name_ "answer",value_ choice
                        ,class_ ("cloze-choice" <> if Just choice == selected then " cloze-choice--tried" else "")
                        ,lang_ (courseTargetTag course),data_ "shortcut" (T.pack (show index))] $ do
                            toHtml choice
                            when (Just choice == selected) $ do
                                span_ [class_ "cloze-choice__state",makeAttributes "aria-hidden" "true"] "×"
                                span_ [class_ "visually-hidden",lang_ (attemptCueTag attempt)] (toHtml (uiText cue UiIncorrect))
            forM_ selected $ \_ -> p_ [id_ "exercise-feedback",class_ "feedback feedback--incorrect",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] (toHtml (uiText cue UiClozeRetry))
        ProductionExercise card state ->
            productionPanel csrf course run attempt card state
        DescriptionExercise generated runtime -> do
            h1_ (toHtml (uiText cue UiDescribeObject))
            renderInteraction (attemptId attempt) csrf generated runtime
            when (ready runtime) $ postForm csrf (routePath (InteractionFinishRoute aid)) (button (uiText cue UiContinue))
        WritingExercise card -> writingPanel cue csrf aid card reviewed
    ratingButtons :: UiMessage -> Html ()
    ratingButtons prompt = fieldset_ $ do
        legend_ (toHtml (uiText cue prompt))
        forM_ [Again,Hard,Good,Easy] $ \rating -> button_ [type_ "submit",name_ "rating",value_ (ratingText rating),class_ "button button-secondary"] (toHtml (ratingLabel cue rating))
