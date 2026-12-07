module TaskFixture (fixedTask) where

import Palaver.Exercise.Live (initialExercise)
import Palaver.Interaction.Types (InteractionContext (..))
import Palaver.GF.Types (ConcreteName (..))
import Palaver.Language (Language (German))
import Palaver.Learning.Types
import Palaver.Exercise.Task (TaskData)
import Palaver.Learning.Store (TaskResolver)

-- Isolated transaction tests supply the single exercise their fixture declares.
fixedTask :: TaskData -> TaskResolver
fixedTask task run entry = Right (initialExercise context task)
  where
    source = maybe "practice" fst (entrySourceStep (runKind run) entry)
    context = InteractionContext (runCourseId run) source German (runCue run) (ConcreteName "FixtureGer")
