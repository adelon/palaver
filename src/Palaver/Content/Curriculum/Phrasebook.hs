module Palaver.Content.Curriculum.Phrasebook (english, finnish, czech) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared
import Palaver.GF.Resources (GrammarId (..))
import Palaver.Content.Story
import Palaver.Content.Curriculum.Stories.TheMitten qualified as Mitten
import Palaver.Content.Curriculum.Stories.KukkoJaKana qualified as Kukko

english, finnish, czech :: CourseSource
english = withStory (German :| [French]) Mitten.story
    (phrasebook "a1-en" English (German :| [Swedish,Finnish,Czech,Mandarin,French]))
finnish = withStory cues Kukko.story (phrasebook "a1-fi" Finnish cues)
  where cues = English :| [German,Swedish,Czech,Mandarin,French]
czech = phrasebook "a1-cs" Czech (English :| [German,Swedish,Finnish,Mandarin,French])

phrasebook :: CourseId -> Language -> NonEmpty Language -> CourseSource
phrasebook key target cues = withEverydayReplies $ CourseSource
    { sourceId = key, sourceTarget = target, sourceDefaultCue = NE.head cues, sourceCues = cues
    , sourceUnits = UnitSource "first-contact" contactUnitTitle contactGoal (contactLesson :| []) :| []
    , sourcePools = [("first-contact",phraseItems)], sourceNamedItems = [], sourceIntents = intents
    , sourceTitle = languageTitle target, sourceGoal = sharedCourseGoal
    , sourceReviewRecipes = [], sourceGrammar = LearningGrammar, sourceUnitChecks = []
    }

withStory :: NonEmpty Language -> StorySpec -> CourseSource -> CourseSource
withStory cues story source = source
    { sourceUnits = sourceUnits source <> (UnitSource "stories" storiesUnitTitle storiesGoal
        (lesson :| []) :| [])
    }
  where
    lesson = (lessonSource ExtraLesson (LessonId (storyId story)) (storyTitles story) (("read",Task (ReadStory story)) :| []))
        {lessonCues=OnlyCues cues}

storiesUnitTitle :: Localized
storiesUnitTitle = localized
        ((English, "Stories") :|
        [(German, "Geschichten"),
         (Swedish, "Berättelser"),
         (Finnish, "Tarinat"),
         (Czech, "Příběhy"),
         (French, "Histoires"),
         (Mandarin, "故事")])

storiesGoal :: Localized
storiesGoal = localized
        ((English, "Read with word meanings and short questions.") :|
        [(German, "Mit Worterklärungen und kurzen Fragen lesen."),
         (Swedish, "Läs med ordförklaringar och korta frågor."),
         (Finnish, "Lue sanaselitysten ja lyhyiden kysymysten avulla."),
         (Czech, "Číst s vysvětlením slov a krátkými otázkami."),
         (French, "Lire avec des explications de mots et de courtes questions."),
         (Mandarin, "借助词义解释和简短问题阅读。")])
