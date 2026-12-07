module Palaver.Web.Learning.View.Practice (practicePage, emptyReview) where

import Control.Monad (unless)
import Data.Text (Text)
import Lucid
import Palaver.Content.Course
import Palaver.Copy
import Palaver.Language (languageTag, Language)
import Palaver.Learning.Plan
import Palaver.Learning.Types
import Palaver.Web.Learning.View.Controls (button, postForm)
import Palaver.Web.Learning.View.Navigation (courseHeading, sessionResumeText)
import Palaver.Web.Routes

practicePage :: Text -> Language -> CompiledCourse -> PracticeAction -> Maybe Run -> ReviewQueue -> Html ()
practicePage csrf cue course action savedReview queue = section_ [class_ "practice-view",lang_ cueTag] $ do
    courseHeading cue course UiPractice
    section_ [class_ "course-next",data_ "practice-next" ""] $ do
        case action of
            ResumePractice run -> do
                h2_ (toHtml (label UiInProgress))
                p_ (toHtml (label (UiStepProgress (runCursor run + 1) (length (runPlan run)))))
                a_ [class_ "button",href_ (routePath (RunRoute (runId run)))] (toHtml (sessionResumeText cue run))
            StartPractice -> do
                h2_ (toHtml (label UiMixedPractice))
                p_ (toHtml (label UiPracticeHelp))
                unless (null (dueReviews queue)) $ p_ [class_ "muted"] (toHtml (label (UiDueReviews (length (dueReviews queue)))))
                postForm csrf (routePath (PracticeStartRoute (courseId course))) (button (label UiStartPractice))
            LearnForPractice -> do
                h2_ (toHtml (label UiMixedPractice))
                p_ (toHtml (label UiPracticeEmpty))
                a_ [class_ "button",href_ (routePath (CourseRoute (courseId course)))] (toHtml (label UiLearn))
                p_ $ a_ [href_ (routePath (VocabularyRoute (courseId course)))] (toHtml (label UiLearnWords))
        case savedReview of
            Just run -> a_ [class_ "button button-secondary",href_ (routePath (RunRoute (runId run))),data_ "review-resume" ""]
                (toHtml (sessionResumeText cue run))
            Nothing -> unless (null (dueReviews queue) && null (firstReviews queue)) $
                postForm csrf (routePath (ReviewRoute (courseId course))) $
                    button_ [type_ "submit",class_ "button button-secondary"] (toHtml (label UiReviewOnly))
  where
    cueTag = languageTag cue
    label = uiText cue

emptyReview :: Language -> CompiledCourse -> Html ()
emptyReview cue course = do
    h1_ (toHtml (uiText cue UiNoReviews))
    p_ (toHtml (uiText cue UiContinueLearning))
    a_ [class_ "button",href_ (routePath (PracticeRoute (courseId course)))] (toHtml (uiText cue UiPractice))
