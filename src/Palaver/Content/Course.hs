module Palaver.Content.Course (CompiledCourse, previewSeed, authoredTasks, module Course) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Task (TaskData, realizeTask)
import Palaver.Language (Language)
import Palaver.Content.Course.Internal (CompiledCourse)
import Palaver.Content.Course.Internal as Course hiding (CompiledCourse)

previewSeed :: AttemptSeed
previewSeed = AttemptSeed 17

authoredTasks :: CompiledCourse -> Either Text [(LessonId, StepId, Language, TaskData)]
authoredTasks course = sequence
    [ (lesson,step,cue,) <$> realizeTask (courseTarget course) cue previewSeed prepared
    | ((lesson,step),prepared) <- Map.toAscList (courseTasks course), cue <- lessonCuesFor course lesson ]
