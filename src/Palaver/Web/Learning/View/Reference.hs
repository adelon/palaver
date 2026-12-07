module Palaver.Web.Learning.View.Reference (referenceFallback, hasReference, referenceAnchor, lessonHelpPanel, referencePage) where

import Control.Monad (forM_, unless, forM)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Lucid
import Palaver.Web.Html.Layout (pinyinLang_)
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Example (PreparedExample(..))
import Palaver.Content.Vocabulary (presentItem, vocabKey, PresentedItem(PresentedItem), StudyItem(itemIntent, itemStudyForm, itemPronunciation), VocabId)
import Palaver.Copy
import Palaver.Exercise.Task (PreparedTask(PreparedCommunication))
import Palaver.Language (languageTag, Language)
import Palaver.Web.Learning.View.Material (renderMaterialPart)
import Palaver.Web.Learning.View.Navigation (courseHeading)
import Palaver.Web.Routes

referenceExamples :: Language -> CompiledCourse -> PublishedLesson -> [Html ()]
referenceExamples cue course lesson = map study studies <> map example examples
  where
    cueTag = languageTag cue
    study :: Material -> Html ()
    study material = article_ [class_ "example",lang_ cueTag] $ do
        renderMaterialPart (materialModel material)
        renderMaterialPart (materialPrompt material)
        forM_ (materialContext material) renderMaterialPart
    example :: PreparedExample -> Html ()
    example value = article_ [class_ "example"] $ do
        forM_ (Map.lookup (courseTarget course) (exampleForms value)) $ \surface ->
            p_ [class_ "example__surface",lang_ (courseTargetTag course)] (toHtml surface)
        forM_ (Map.lookup cue (exampleForms value)) $ \translation ->
            p_ [class_ "example__translation",lang_ cueTag] (toHtml translation)
        forM_ (exampleGloss value) $ \gloss -> details_ [class_ "example__gloss"] $ do
            summary_ (toHtml (label UiEnglishGloss))
            p_ [lang_ "en"] (toHtml gloss)
            p_ [class_ "muted"] (toHtml (label UiGlossKey))
    label = uiText cue
    examples = Map.findWithDefault [] (lessonId lesson) (courseExamples course)
    studies = [material | (step,_) <- NE.toList (lessonSteps lesson)
        ,Just (PreparedCommunication _ presentations) <- [Map.lookup (lessonId lesson,step) (courseTasks course)]
        ,Just material <- [Map.lookup cue presentations],materialAssessment material == Study]

referenceWordIds :: PublishedLesson -> [VocabId]
referenceWordIds lesson = [ref | (_,Introduce ref) <- NE.toList (lessonSteps lesson)]

hasReference :: Language -> CompiledCourse -> PublishedLesson -> Bool
hasReference cue course lesson = not (null (referenceExamples cue course lesson)
    && null (referenceWordIds lesson) && null (lessonHelp lesson))

lessonHelpPanel :: Language -> CompiledCourse -> LessonId -> Maybe Text -> Html ()
lessonHelpPanel cue course key visibleNote = forM_ (findLesson course key) $ \lesson -> do
    let notes = filter (\note -> Just (helpId note) /= visibleNote) (lessonHelp lesson)
    unless (null notes) $ details_ [class_ "lesson-help",lang_ cueTag] $ do
        summary_ (toHtml (uiText cue UiHelp))
        forM_ notes (p_ . toHtml . helpText)
  where cueTag = languageTag cue

referenceAnchor :: LessonId -> Text
referenceAnchor key = "reference-" <> unLessonId key

referencePage :: Language -> CompiledCourse -> Maybe LessonId -> Either Text (Html ())
referencePage cue course selected = do
    units <- forM (courseUnits course) $ \unit -> do
        let visible lesson = cue `elem` lessonCuesFor course (lessonId lesson) && hasReference cue course lesson
        lessons <- forM (filter visible (NE.toList (unitLessons unit))) $ \lesson -> do
            items <- forM (referenceWordIds lesson) $ \ref -> do
                item <- maybe (Left ("Missing reference item " <> vocabKey ref)) Right (Map.lookup ref (courseVocabulary course))
                presentItem cue item
            pure (lesson,items)
        pure (unit,lessons)
    pure $ section_ [class_ "reference-view",lang_ cueTag] $ do
        courseHeading cue course UiReference
        h2_ (toHtml (label UiReference))
        p_ $ a_ [href_ (routePath (VocabularyRoute (courseId course)))] (toHtml (label UiVocabulary))
        forM_ units $ \(unit,lessons) ->
            unless (null lessons) $ section_ [class_ "reference-unit"] $ do
                unless (map (lessonTitle . fst) lessons == [unitTitle unit]) $
                    h3_ (toHtml (unitTitle unit))
                forM_ lessons $ \(lesson,items) -> details_ ([class_ "reference-topic",id_ (referenceAnchor (lessonId lesson)),data_ "lesson-reference" (unLessonId (lessonId lesson))]
                    <> [open_ "" | selected == Just (lessonId lesson)]) $ do
                    summary_ (toHtml (lessonTitle lesson))
                    sequence_ (referenceExamples cue course lesson)
                    lessonHelpPanel cue course (lessonId lesson) Nothing
                    forM_ items $ \(PresentedItem item reference) -> article_ [class_ "reference-word"] $ do
                        p_ [class_ "reference-word__surface",lang_ (courseTargetTag course)] (toHtml (itemStudyForm item))
                        p_ [lang_ cueTag] (toHtml reference)
                        forM_ (itemPronunciation item) (p_ [pinyinLang_] . toHtml)
                        forM_ (Map.lookup cue (itemIntent item)) (p_ [class_ "muted"] . toHtml)
  where
    cueTag = languageTag cue
    label = uiText cue

referenceFallback :: Language -> CompiledCourse -> Html ()
referenceFallback cue course = a_ [href_ (routePath (CourseRoute (courseId course)))] (toHtml (uiText cue UiBackToCourse))
