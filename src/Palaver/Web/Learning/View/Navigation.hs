module Palaver.Web.Learning.View.Navigation (courseHeading, courseProgressCounts, sessionTitle, sessionResumeText, sessionHome) where

import Control.Monad (forM_)
import Data.List (find)
import Data.Text (Text)
import Lucid
import Lucid.Base (makeAttributes)
import Palaver.Content.Course
import Palaver.Copy
import Palaver.Language (Language)
import Palaver.Learning.Plan
import Palaver.Learning.Types
import Palaver.Web.Html.Layout
import Palaver.Web.Routes

courseHeading :: Language -> CompiledCourse -> UiMessage -> Html ()
courseHeading cue course current = do
    header_ [class_ "course-heading"] $ h1_ (toHtml (languageName cue (courseTarget course)))
    nav_ [class_ "course-nav",ariaLabel_ (label UiPrimaryNavigation)] $
        forM_ [(UiLearn,CourseRoute),(UiVocabulary,VocabularyRoute),(UiPractice,PracticeRoute),(UiReference,ReferenceRoute)] $ \(destination,route) ->
            a_ ([href_ (routePath (route (courseId course)))] <> [class_ "course-nav__reference" | destination == UiReference]
                <> [makeAttributes "aria-current" "page" | destination == current]) (toHtml (label destination))
  where label = uiText cue

courseProgressCounts :: CompiledCourse -> LearnerFacts -> (Int,Int)
courseProgressCounts course facts = (completed,length lessons)
  where
    lessons = courseLessons course
    completed = length [() | lesson <- lessons,lessonCovered course facts (lessonId lesson)]

sessionTitle :: Language -> CompiledCourse -> Run -> Text
sessionTitle cue course run = case runKind run of
    Guided key -> maybe (uiText cue UiLearn) lessonTitle (courseIn (runCue run) course >>= (\edition -> findLesson edition key))
    MixedPractice -> uiText cue UiPractice
    ReviewOnly{} -> uiText cue UiReview
    Vocabulary -> uiText cue UiVocabulary
    UnitCheck key -> uiText cue UiUnitCheck <> " · " <>
        maybe (unUnitId key) unitTitle (courseIn (runCue run) course >>= find ((== key) . unitId) . courseUnits)

sessionResumeText :: Language -> Run -> Text
sessionResumeText cue run = uiText cue (case runKind run of
    Guided _ -> UiContinueLesson
    MixedPractice -> UiContinuePractice
    ReviewOnly{} -> UiContinueReview
    Vocabulary -> UiContinueVocabulary
    UnitCheck _ -> UiContinueUnitCheck)
    <> if runCue run == cue then "" else " · " <> languageName cue (runCue run)

sessionHome :: CompiledCourse -> Run -> Text
sessionHome course run = routePath (destination (courseId course))
  where
    destination = case runKind run of
        Vocabulary -> VocabularyRoute
        MixedPractice -> PracticeRoute
        ReviewOnly{} -> PracticeRoute
        Guided _ -> CourseRoute
        UnitCheck _ -> CourseRoute
