module Palaver.Web.Learning.View.Home (preference, homePage) where

import Control.Monad (forM_, when, unless)
import Data.Char (isMark)
import Data.List (partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down(..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Normalize (NormalizationMode(NFD), normalize)
import Data.Time (UTCTime)
import Lucid
import Lucid.Base (makeAttributes)
import Palaver.Content.Course
import Palaver.Copy
import Palaver.Language (Language, languageTag, languages)
import Palaver.Learning.Types
import Palaver.Web.Learning.View.Controls (hidden)
import Palaver.Web.Learning.View.Navigation (courseProgressCounts)
import Palaver.Web.Routes

preference :: Text -> Language -> Html ()
preference csrf cue = header_ [class_ "app-toolbar"] $
    form_ [class_ "language-selector",method_ "post",action_ (routePath PreferencesRoute)] $ do
        hidden "csrf" csrf
        label_ [class_ "language-selector__label",for_ "cue-language"] (toHtml (label UiLanguageSelectorLabel))
        select_ [class_ "language-selector__select",id_ "cue-language",name_ "language",data_ "auto-submit" "true"] $
            forM_ languages $ \(code,name) ->
                option_ ([value_ code,lang_ code] <> [selected_ "selected" | code == cueTag]) (toHtml name)
        button_ [class_ "language-selector__submit",type_ "submit"] (toHtml (label UiApply))
  where
    cueTag = languageTag cue
    label = uiText cue

homePage :: Language -> Map.Map CourseId UTCTime -> [(CompiledCourse,LearnerFacts)] -> Html ()
homePage cue activity courses = section_ [class_ "home-view"] $ do
    header_ [class_ "page-heading"] $
        h1_ [id_ "home-title"] (toHtml (uiText cue (if null active then UiStartNewCourse else UiYourCourses)))
    group "active-courses" True (sortOn recent active)
    group "new-courses" False (sortOn alphabetical inactive)
  where
    title course = languageName cue (courseTarget course)
    alphabetical (course,_) = (T.filter (not . isMark) (normalize NFD (T.toCaseFold (title course))),title course,courseId course)
    recent entry@(course,_) = (Down (Map.lookup (courseId course) activity),alphabetical entry)
    (active,inactive) = partition (\(course,_) -> Map.member (courseId course) activity) courses
    group :: Text -> Bool -> [(CompiledCourse,LearnerFacts)] -> Html ()
    group key started entries = unless (null entries) $ do
        let firstGroup = started || null active
            headingId = if firstGroup then "home-title" else key <> "-title"
        section_ [class_ "home-course-group",id_ key,makeAttributes "aria-labelledby" headingId] $ do
            unless firstGroup $ h2_ [class_ "home-course-group__title",id_ headingId] (toHtml (uiText cue UiStartNewCourse))
            div_ [class_ "course-list"] (mapM_ (card started firstGroup) entries)
    card :: Bool -> Bool -> (CompiledCourse,LearnerFacts) -> Html ()
    card started firstGroup (course,facts) = do
        let (completed,total) = courseProgressCounts course facts
            percent = if total == 0 then 0 else completed * 100 `div` total
        article_ [class_ (if started then "course-summary" else "course-summary course-summary--unstarted")] $
            a_ [class_ "course-summary__link",href_ (routePath (CourseRoute (courseId course)))] $ do
                (if firstGroup then h2_ else h3_) [class_ "course-summary__title"] (toHtml (title course))
                when started $ p_ [class_ "course-summary__progress"] $ do
                    span_ (toHtml (uiText cue UiCourseProgress))
                    strong_ (toHtml (T.pack (show percent) <> "%"))
                span_ [class_ "course-summary__arrow",makeAttributes "aria-hidden" "true"] mempty
