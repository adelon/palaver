module Palaver.Content.Report (courseReport) where

import Data.Aeson (Value, object, (.=))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Palaver.Language (languageTag)
import Palaver.Content.Compile (constructionSamples)
import Palaver.Content.Communication
import Palaver.Content.Communication.Material (materialValue)
import Palaver.Content.Course
import Palaver.Content.Example (exampleValue)
import Palaver.Content.Vocabulary (vocabKey)
import Palaver.Exercise.Task

courseReport :: CompiledCourse -> Either Text Value
courseReport course = do
    samples <- authoredTasks course
    let tasks = [object ["lesson" .= lesson,"step" .= step,"cue" .= cue,"data" .= taskDataValue task]
                | (lesson,step,cue,task) <- samples]
    pure (object ["course" .= courseId course,"target" .= courseTargetTag course,"cues" .= courseCueTags course
        ,"lessons" .= map lessonValue (allLessons course)
        ,"items" .= map vocabKey (Map.keys (courseVocabulary course)),"reviews" .= map cardKey (Map.keys (courseReviews course))
        ,"tasks" .= tasks
        ,"unitChecks" .= Map.map (map unitCheckValue . NE.toList) (courseUnitChecks course)
        ,"constructionRecipes" .= [object ["family" .= unReviewFamilyId constructionFamily,"gate" .= constructionGate
            ,"recipe" .= recipeValue constructionRecipe,"phrase" .= fmap vocabKey constructionPhrase]
            | ConstructionReview{constructionFamily,constructionGate,constructionRecipe,constructionPhrase} <- Map.elems (courseReviews course)]
        ,"constructionCoverage" .= [object ["family" .= unReviewFamilyId family,"gate" .= gate,"case" .= communicationValue selected
            ,"teachingSlots" .= map vocabKey (communicationSlots selected),"presentations" .= Map.map materialValue materials]
            | (family,gate,selected,materials) <- constructionSamples course]])
  where
    lessonValue lesson = object
        ["id" .= key, "track" .= track, "help" .= Map.fromList localizedHelp
        ,"skills" .= lessonSkills lesson, "cues" .= lessonCues lesson
        ,"prerequisites" .= Map.findWithDefault [] key (coursePrerequisites course)
        ,"vocabulary" .= map vocabKey (Map.findWithDefault [] key (courseLessonVocabulary course))
        ,"requires" .= lessonRequires lesson, "notes" .= lessonNotes lesson
        ,"examples" .= map exampleValue (Map.findWithDefault [] key (courseExamples course))]
      where
        key = lessonId lesson
        track = case lessonTrack lesson of
            CourseLesson -> "course"
            ExtraLesson -> "extra" :: Text
        localizedHelp = [(languageTag cue, map helpText (lessonHelp translatedLesson))
            | cue <- NE.toList (lessonCues lesson), Just edition <- [courseIn cue course]
            , Just translatedLesson <- [findLesson edition key]]
