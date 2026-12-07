module Palaver.Content.Curriculum.German (course) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared
import Palaver.GF.Resources (GrammarId (..))

course :: CourseSource
course = withEverydayReplies $ CourseSource
    { sourceId = "a1-de", sourceTarget = German, sourceDefaultCue = English, sourceCues = English :| [Swedish,Czech,Mandarin,French,Finnish]
    , sourceUnits = UnitSource "first-contact" contactUnitTitle contactGoal (contactLesson :| []) :|
        [UnitSource "familiar-things" thingsUnitTitle thingsGoal (fullLesson (animalLesson nouns articlesHelp) :| [fullLesson (objectLesson nouns articlesHelp)])
        ,UnitSource "descriptions" descriptionsUnitTitle descriptionsGoal ((descriptions){lessonCues=OnlyCues (English :| [Swedish])} :| [])]
    , sourcePools = [("first-contact",phraseItems),("familiar-things",animalItems <> objectItems),("properties",propertyItems)]
    , sourceNamedItems = [], sourceIntents = intents
    , sourceTitle = languageTitle German, sourceGoal = sharedCourseGoal
    , sourceReviewRecipes =
        [ArticleRecipe nounPool "things-two" ["articles"]], sourceGrammar = LearningGrammar, sourceUnitChecks = []
    }
  where
    fullLesson lesson = lesson{lessonCues=ExceptCues (Finnish :| [])}

nouns :: NounTeaching
nouns = NounTeaching { nounExpression = DefiniteNoun, nounOrthography = StrictOrthography, nounGloss = False }

descriptions :: LessonSource
descriptions = descriptionLesson descriptionsHelp [] []
    [("red-house","house_N","red_A"),("cold-car","car_N","cold_A")]

articlesHelp :: Localized
articlesHelp = localized
        ((English, "Learn each German noun with der, die or das. These are nominative singular forms; articles change in other cases.") :|
        [(Swedish, "Lär dig varje tyskt substantiv med der, die eller das. Här används nominativ singular; artikeln ändras i andra kasus."),
         (Czech, "Německá podstatná jména se učte se členem der, die nebo das. Zde jde o první pád jednotného čísla; v jiných pádech se člen mění."),
         (French, "Apprenez chaque nom allemand avec der, die ou das. Ce sont les formes du nominatif singulier ; l’article change selon le cas."),
         (Mandarin, "学习德语名词时，请连同 der、die 或 das 一起记忆。这里使用单数主格；冠词会随格的变化而变化。")])

descriptionsHelp :: Localized
descriptionsHelp = localized
        ((English, "Use the definite article and ist: Das Haus ist rot. The adjective after ist does not change with the noun’s gender.") :|
        [(Swedish, "Använd bestämd artikel och ist: Das Haus ist rot. Adjektivet efter ist böjs inte efter substantivets genus."),
         (Czech, "Použijte určitý člen a ist: Das Haus ist rot. Přídavné jméno po ist nemění tvar podle rodu."),
         (French, "Utilisez l’article défini et ist : Das Haus ist rot. L’adjectif après ist ne varie pas selon le genre du nom."),
         (Mandarin, "使用定冠词和 ist：Das Haus ist rot。ist 后的形容词不随名词的性变化。")])
