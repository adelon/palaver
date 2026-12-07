module Palaver.Web.Learning.View.Course (coursePage) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, when, unless)
import Data.List (find)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Palaver.Content.Course
import Palaver.Content.Surface (promptSeparator)
import Palaver.Copy
import Palaver.Language (languageTag, Language)
import Palaver.Learning.Plan
import Palaver.Learning.Types
import Palaver.Web.Html.Layout
import Palaver.Web.Learning.View.Controls (postForm)
import Palaver.Web.Learning.View.Navigation (courseHeading, courseProgressCounts, sessionTitle, sessionResumeText)
import Palaver.Web.Learning.View.Reference (hasReference, referenceAnchor)
import Palaver.Web.Routes

coursePage :: Text -> Language -> CompiledCourse -> LearnerFacts -> [Run] -> ReviewQueue -> Html ()
coursePage csrf cue course facts runs queue = section_ [class_ "course-view"] $ do
    courseHeading cue course UiLearn
    section_ [class_ "course-next",id_ "course-next",ariaLabel_ (label UiLearn)] $ case position of
        Nothing -> do
            h2_ (toHtml (label UiCourseComplete))
            p_ (toHtml (label UiCourseCompleteHelp))
            a_ [class_ "button",href_ (routePath (PracticeRoute (courseId course))),data_ "course-primary" ""] (toHtml (label UiPractice))
        Just (unit,lesson) -> do
            p_ [class_ "course-next__label"] (toHtml (label (if currentRun == Nothing then UiNextLesson else UiInProgress)))
            h2_ [lang_ (maybe (lessonCue lesson) runCueTag currentRun)] (toHtml (case currentRun of
                Just run | isUnitCheck (runKind run) -> sessionTitle (runCue run) course run
                _ -> lessonName lesson))
            let savedUnit = do
                    run <- pending lesson
                    edition <- courseIn (runCue run) course
                    find ((== unitId unit) . unitId) (courseUnits edition)
            p_ [class_ "course-next__goal",lang_ (lessonCue lesson)] (toHtml (unitGoal (maybe unit id savedUnit)))
            case currentRun of
                Just run -> do
                    p_ [class_ "course-next__position"] (toHtml (label (UiStepProgress (runCursor run + 1) (length (runPlan run)))))
                    resume "button" True run
                Nothing -> startButton "button" True lesson
    div_ [class_ "course-alternatives"] $ do
        a_ [href_ (maybe (routePath (VocabularyRoute (courseId course))) (routePath . RunRoute . runId) vocabulary),data_ "vocabulary-link" ""] $ do
            strong_ (toHtml (maybe (label UiVocabulary) (sessionResumeText cue) vocabulary))
            when (vocabulary == Nothing) $ do
                let wordQueue = vocabularyReviews course queue
                unless (null (dueReviews wordQueue) && null (firstReviews wordQueue)) $
                    span_ [class_ "muted"] (toHtml (label (if null (dueReviews wordQueue)
                        then UiReadyCards (length (firstReviews wordQueue)) else UiDueReviews (length (dueReviews wordQueue)))))
        a_ [href_ (maybe (routePath (PracticeRoute (courseId course))) (routePath . RunRoute . runId) practice),data_ "practice-link" ""] $
            strong_ (toHtml (maybe (label UiPractice) (sessionResumeText cue) practice))
    unless (null branches) $ section_ [class_ "course-paused"] $ do
        h2_ (toHtml (label UiSavedSessions))
        ul_ [class_ "lesson-list"] $ forM_ branches $ \run -> li_ [class_ "lesson-row"] $ do
            p_ [class_ "lesson-row__title",lang_ (runCueTag run)] (toHtml (sessionTitle (runCue run) course run))
            resume "lesson-row__action" False run
    unless (null runs) $ details_ [class_ "session-options"] $ do
        summary_ (toHtml (label UiSessionOptions))
        forM_ runs $ \run -> postForm csrf (routePath (RunAbandonRoute (runId run))) $
            button_ [type_ "submit",class_ "button button-secondary"] $ do
                toHtml (label UiEndSession <> " · ")
                span_ [lang_ (runCueTag run)] (toHtml (sessionTitle (runCue run) course run))
    section_ [class_ "course-outline",ariaLabel_ (label UiCourseOutline)] $ do
        h2_ (toHtml (label UiCourseOutline))
        div_ [class_ "progress-meter"] $ do
            progress_ [max_ (T.pack (show total)),value_ (T.pack (show completedCount)),ariaLabel_ (label UiCourseProgress)] mempty
            span_ [class_ "progress-meter__value"] (toHtml (T.pack (show completedCount) <> " / " <> T.pack (show total)))
        outline CourseLesson
    unless (null extras) $ details_ [class_ "course-extras"] $ do
        summary_ $ h2_ (toHtml (label UiExtraLessons))
        outline ExtraLesson
    unless (null otherLessons) $ details_ $ do
        summary_ (toHtml (label UiOtherLanguageLessons))
        ul_ $ forM_ otherLessons $ \(lesson,cues) -> li_ $ do
            let fallbackCue = if courseDefaultCue course `elem` cues then courseDefaultCue course else NE.head cues
            span_ [lang_ (languageTag fallbackCue)] (toHtml (lessonTitle lesson))
            toHtml (" — " <> T.intercalate ", " (map (languageName cue) (NE.toList cues)))
        a_ [href_ (routePath HomeRoute <> "#cue-language")] (toHtml (label UiChangeLanguage))
  where
    cueTag = languageTag cue
    label = uiText cue
    action = nextCourseAction runs <$> position
    currentRun = case action of Just (ResumeLesson run) -> Just run; Just (ResumeCheck run) -> Just run; _ -> Nothing
    practice = find ((== MixedPractice) . runKind) runs <|> find ((== ReviewOnly Nothing) . runKind) runs
    vocabulary = find ((== Vocabulary) . runKind) runs
    branches = [run | run <- runs,not (allowsRecall (runKind run)),Just run /= currentRun]
    pending lesson = find ((== Guided (lessonId lesson)) . runKind) runs
    position = coursePosition course facts
    currentLesson = snd <$> position
    lessonCue lesson = maybe cueTag runCueTag (pending lesson)
    lessonName lesson = maybe (lessonTitle lesson) (\run -> sessionTitle (runCue run) course run) (pending lesson)
    complete lesson = lessonId lesson `elem` completedLessons facts
    covered lesson = lessonCovered course facts (lessonId lesson)
    extras = filter (\lesson -> lessonTrack lesson == ExtraLesson && cue `elem` lessonCuesFor course (lessonId lesson)) (allLessons course)
    otherLessons = [(lesson,cues) | lesson <- allLessons course, let cues = lessonCues lesson, cue `notElem` cues]
    (completedCount,total) = courseProgressCounts course facts
    resume :: Text -> Bool -> Run -> Html ()
    resume style primary run = a_ ([class_ style,href_ (routePath (RunRoute (runId run)))]
        <> [data_ "course-primary" "" | primary]
        <> [data_ "resume-lesson" key | Guided (LessonId key) <- [runKind run]]) (toHtml (sessionResumeText cue run))
    startButton :: Text -> Bool -> PublishedLesson -> Html ()
    startButton style primary lesson = postForm csrf (routePath (LessonStartRoute (courseId course) (lessonId lesson))) $
        button_ ([type_ "submit",class_ style,ariaLabel_ (label (if covered lesson then UiReplayLesson else UiStartLesson) <> promptSeparator cue <> lessonName lesson)]
            <> [data_ "course-primary" "" | primary]) (toHtml (label (if covered lesson then UiReplayLesson else UiStartLesson)))
    outline :: LessonTrack -> Html ()
    outline track = forM_ (NE.toList (courseUnits course)) $ \unit -> do
        let lessons = filter (\lesson -> lessonTrack lesson == track && cue `elem` lessonCuesFor course (lessonId lesson)) (NE.toList (unitLessons unit))
            active = track == CourseLesson && (unitId . fst <$> position) == Just (unitId unit)
        unless (null lessons) $ details_ ([class_ "course-unit",data_ "course-unit" (unUnitId (unitId unit))] <> [open_ "" | active]) $ do
            summary_ $ do
                h3_ (toHtml (unitTitle unit))
                span_ [class_ "course-unit__count"] (toHtml (label (if track == CourseLesson && unitId unit `elem` placedUnits facts then UiUnitPassed
                    else UiProgressComplete (length (filter complete lessons)) (length lessons))))
            when (track == CourseLesson) $ forM_ (readyUnitCheck course position (unitId unit)) $ \entries ->
                div_ [class_ "unit-check"] $ case find ((== UnitCheck (unitId unit)) . runKind) runs of
                    Just run -> resume "button button-secondary" False run
                    Nothing -> do
                        p_ [class_ "muted"] (toHtml (label (UiUnitCheckHelp (NE.length entries))))
                        postForm csrf (routePath (CheckStartRoute (courseId course) (unitId unit))) $
                            button_ [type_ "submit",class_ "button button-secondary"] (toHtml (label UiStartUnitCheck))
            ol_ [class_ "lesson-list"] $ forM_ lessons $ \lesson -> li_ [class_ "lesson-row",data_ "lesson" (unLessonId (lessonId lesson))] $ do
                div_ [class_ "lesson-row__heading"] $ do
                    span_ [class_ "lesson-row__title",lang_ (lessonCue lesson)] (toHtml (lessonName lesson))
                    span_ [class_ "lesson-row__state"] (toHtml (label (if pending lesson /= Nothing then UiInProgress else if complete lesson then UiCompleted else if covered lesson then UiCoveredByCheck else if Just lesson == currentLesson then UiNextLesson else UiUpcoming)))
                div_ [class_ "lesson-row__actions"] $ do
                    if Just lesson == currentLesson && not (maybe False (isUnitCheck . runKind) currentRun)
                        then a_ [class_ "lesson-row__action",href_ "#course-next"] (toHtml (label (if currentRun == Nothing then UiStartLesson else UiContinueLesson)))
                        else case pending lesson of
                            Just run -> resume "lesson-row__action" False run
                            Nothing | lessonAvailable course facts currentLesson (lessonId lesson) -> startButton "lesson-row__action" False lesson
                            Nothing | not (lessonReady course facts (lessonId lesson)) -> p_ [class_ "muted"] $ toHtml (label UiFirstComplete <> " " <> T.intercalate ", "
                                [lessonName prerequisite | key <- Map.findWithDefault [] (lessonId lesson) (coursePrerequisites course)
                                    ,not (lessonCovered course facts key),Just prerequisite <- [findLesson course key]])
                            Nothing -> pure ()
                    when (hasReference cue course lesson) $ do
                        let key = lessonId lesson
                            url = routePath (LessonReferenceRoute (courseId course) key) <> "#" <> referenceAnchor key
                        a_ [class_ "lesson-row__reference",href_ url] (toHtml (label UiReference))
