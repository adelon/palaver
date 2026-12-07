module Palaver.Web.Learning.View.Session (stepPage) where

import Control.Monad (forM_, when)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Palaver.Web.Html.Layout (pinyinLang_)
import Palaver.Content.Course
import Palaver.Content.Vocabulary (PresentedItem(PresentedItem), StudyItem(itemPronunciation, itemStudyForm, itemIntent))
import Palaver.Copy
import Palaver.Language (languageTag, Language)
import Palaver.Learning.Plan
import Palaver.Learning.Service (StepView(..))
import Palaver.Learning.Types
import Palaver.Web.Html.Speech (renderSpeechForm)
import Palaver.Web.Learning.View.Controls (hidden, button, postForm)
import Palaver.Web.Learning.View.Exercise (attemptPanel)
import Palaver.Web.Learning.View.Navigation (sessionTitle, sessionResumeText, sessionHome)
import Palaver.Web.Learning.View.Reference (lessonHelpPanel)
import Palaver.Web.Routes

stepPage :: Set Language -> Text -> Language -> CompiledCourse -> Run -> StepView -> Maybe CourseAction -> Html ()
stepPage supported csrf cue course run view next = do
    case view of
        Exercise attempt -> attemptPanel supported csrf course run attempt Nothing
        RunFinished | runStatus run == NeedsPractice -> section_ [class_ "session-completion"] $ do
            h1_ (toHtml (label UiCheckNeedsPractice))
            p_ (toHtml (label UiCheckPositionUnchanged))
            let failedPosition = runCursor run - 1
            forM_ (checkLessonAt run failedPosition >>= findLesson course) $ \lesson ->
                h2_ (toHtml (lessonTitle lesson))
            postForm csrf (routePath (RunLearnRoute (runId run))) $ do
                hidden "position" (T.pack (show failedPosition))
                button (label UiLearn)
            p_ $ a_ [href_ (routePath (CourseRoute (courseId course)))] (toHtml (label UiBackToCourse))
        RunFinished -> section_ [class_ "session-completion"] $ do
            h1_ (toHtml (label (if finishedCourse then UiCourseComplete else if runStatus run == Completed
                then if isUnitCheck (runKind run) then UiUnitPassed else UiSessionComplete else UiSessionEnded)))
            if finishedCourse then p_ (toHtml (label UiCourseCompleteHelp))
              else p_ [class_ "session-summary"] (toHtml (label (UiProgressComplete (runCursor run) (length (runPlan run)))))
            when (next == Nothing && runKind run /= Vocabulary) $ do
                p_ $ a_ [class_ "button",href_ (routePath (PracticeRoute (courseId course)))] (toHtml (label UiPractice))
                p_ $ a_ [class_ "button button-secondary",href_ (routePath (VocabularyRoute (courseId course)))] (toHtml (label UiVocabulary))
            when (runKind run == Vocabulary) $ p_ $
                a_ [class_ "button",href_ (sessionHome course run)] (toHtml (label UiBackToVocabulary))
            when (allowsRecall (runKind run) && runKind run /= Vocabulary && next /= Nothing) $ p_ $
                a_ [class_ "button button-secondary",href_ (sessionHome course run)] (toHtml (label UiBackToPractice))
            forM_ next $ \action -> section_ [class_ "session-next"] $ case action of
                StartLesson lesson -> do
                    p_ [class_ "course-next__label"] (toHtml (label UiNextLesson))
                    h2_ (toHtml (lessonTitle lesson))
                    postForm csrf (routePath (LessonStartRoute (courseId course) (lessonId lesson))) (button (label UiStartLesson))
                ResumeLesson active -> do
                    p_ [class_ "course-next__label"] (toHtml (label UiInProgress))
                    h2_ [lang_ (runCueTag active)] (toHtml (sessionTitle (runCue active) course active))
                    a_ [class_ "button",href_ (routePath (RunRoute (runId active)))] (toHtml (sessionResumeText cue active))
                ResumeCheck active -> do
                    h2_ [lang_ (runCueTag active)] (toHtml (sessionTitle (runCue active) course active))
                    a_ [class_ "button",href_ (routePath (RunRoute (runId active)))] (toHtml (sessionResumeText cue active))
            p_ $ a_ [class_ "button button-secondary",href_ (routePath (CourseRoute (courseId course)))] (toHtml (label UiBackToCourse))
        Introduction (PresentedItem item reference) -> do
            progress
            h1_ [class_ "study-expression",lang_ (courseTargetTag course)] (toHtml (itemStudyForm item))
            p_ [lang_ cueTag] (toHtml reference)
            forM_ (Map.lookup cue (itemIntent item)) (p_ . toHtml)
            forM_ (itemPronunciation item) (p_ [pinyinLang_] . toHtml)
            when (Set.member (courseTarget course) supported) $
                forM_ currentEntry $ \entry -> renderSpeechForm cue (routePath (RunSpeechRoute (runId run))) csrf
                    [("position",T.pack (show (runCursor run))),("step",unStepId (entryStep entry))] (toHtml (label UiListen))
            continue
            case runKind run of Guided lesson -> lessonHelpPanel cue course lesson Nothing; _ -> mempty
  where
    cueTag = languageTag cue
    label = uiText cue
    finishedCourse = runStatus run == Completed && next == Nothing && case runKind run of
        UnitCheck _ -> True
        Guided key -> maybe False ((== CourseLesson) . lessonTrack) (findLesson course key)
        _ -> False
    progress = p_ [class_ "lesson-progress"] (toHtml (label (UiStepProgress (runCursor run + 1) (length (runPlan run)))))
    currentEntry = entryAt run (runCursor run)
    continue = case currentEntry of
        Nothing -> mempty
        Just entry -> postForm csrf (routePath (RunContinueRoute (runId run))) $ do
            hidden "position" (T.pack (show (runCursor run)))
            hidden "step" (unStepId (entryStep entry))
            button (label UiContinue)
