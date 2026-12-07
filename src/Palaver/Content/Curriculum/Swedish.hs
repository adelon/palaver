module Palaver.Content.Curriculum.Swedish (course) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Content.Vocabulary (lexical)
import Data.List.NonEmpty qualified as NE
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared
import Palaver.GF.Resources (GrammarId (..))

course :: CourseSource
course = withEverydayReplies $ CourseSource
    { sourceId = "a1-sv", sourceTarget = Swedish, sourceDefaultCue = English, sourceCues = English :| [German,Czech,Mandarin,French,Finnish]
    , sourceUnits = UnitSource "first-contact" contactUnitTitle contactGoal (contactLesson :| []) :|
        [UnitSource "familiar-things" thingsUnitTitle thingsGoal (fullLesson (animalLesson nouns articlesHelp) :| [fullLesson (objectLesson nouns articlesHelp)])
        ,UnitSource "descriptions" descriptionsUnitTitle descriptionsGoal (fullLesson (descriptions) :| [])]
    , sourcePools = [("first-contact",phraseItems),("familiar-things",animalItems <> objectItems),("properties",propertyItems)]
    , sourceNamedItems = [], sourceIntents = intents
    , sourceTitle = languageTitle Swedish, sourceGoal = sharedCourseGoal
    , sourceReviewRecipes = [ArticleRecipe nounPool "things-two" ["articles"]], sourceGrammar = LearningGrammar, sourceUnitChecks = []
    }
  where fullLesson lesson = lesson{lessonCues=ExceptCues (Finnish :| [])}

nouns :: NounTeaching
nouns = NounTeaching { nounExpression = IndefiniteNoun, nounOrthography = AllowSwedishMarkOmission, nounGloss = True }

descriptions :: LessonSource
descriptions = descriptionLesson descriptionsHelp examples practice
    [("red-car","car_N","red_A"),("red-house","house_N","red_A")
    ,("cold-house","house_N","cold_A"),("red-fox","fox_N","red_A")
    ,("cold-car","car_N","cold_A"),("red-apple","apple_N","red_A")]
  where
    examples = [ExampleSpec (PredicateAdjective (lexical noun) (lexical adjective)) True | (noun,adjective) <- [("car_N","red_A"),("fox_N","red_A"),("house_N","cold_A")]]
    practice =
        [("match-properties",Task (MatchItems (map Word (NE.toList propertyItems)
            <> map (DefiniteNoun . lexical) ["fox_N","dog_N","house_N"])))
        ,("cloze-red-fox",Task (agreement "fox_N" "red_A" "house_N"))
        ,("cloze-cold-house",Task (agreement "house_N" "cold_A" "fox_N"))
        ,("produce-red-fox",Task (Produce (PredicateAdjective (lexical "fox_N") (lexical "red_A")) AllowSwedishMarkOmission))]
    agreement noun adjective contrast = Cloze (ClozeSpec
        (PredicateAdjective (lexical noun) (lexical adjective)) (lexical adjective)
        [(PredicateAdjective (lexical contrast) (lexical adjective),lexical adjective)] ["descriptions"])

articlesHelp :: Localized
articlesHelp = localized
        ((English, "Learn each Swedish noun with en or ett.") :|
        [(German, "Lerne jedes schwedische Substantiv mit en oder ett."),
         (Czech, "Švédská podstatná jména se učte se členem en nebo ett."),
         (French, "Apprenez chaque nom suédois avec en ou ett."),
         (Mandarin, "学习瑞典语名词时，请连同 en 或 ett 一起记忆。")])

descriptionsHelp :: Localized
descriptionsHelp = localized
        ((English, "An ett-word often gives the adjective a -t ending: huset är rött. Compare räven är röd. The definite form is attached to the noun.") :|
        [(German, "Bei ett-Wörtern erhält das Adjektiv oft -t: huset är rött. Bei en-Wörtern: räven är röd. Die bestimmte Form steht am Substantiv."),
         (Czech, "U slov se členem ett má přídavné jméno často koncovku -t: huset är rött. U slov se členem en: räven är röd. Určitost se vyjadřuje koncovkou podstatného jména."),
         (French, "Avec un nom en ett, l’adjectif prend souvent -t : huset är rött. Avec un nom en en : räven är röd. La forme définie se marque à la fin du nom."),
         (Mandarin, "ett 类名词后的形容词通常加 -t：huset är rött。en 类名词则如：räven är röd。名词词尾表示定指。")])
