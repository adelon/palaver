module Palaver.Content.Curriculum.French (course) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared
import Palaver.Content.Communication
import Palaver.Content.Communication.Address
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary
import Palaver.GF.Resources (GrammarId (..))

course :: CourseSource
course = withEverydayReplies $ CourseSource
    { sourceId = "a1-fr", sourceTarget = French, sourceDefaultCue = English, sourceCues = English :| [German,Swedish,Finnish,Czech,Mandarin]
    , sourceUnits = UnitSource "first-contact" contactUnitTitle contactGoal (contactLesson :| []) :|
        [UnitSource "address" addressUnitTitle addressGoal (episode "address-coming" addressComingLessonTitle "come_V" :| [episode "address-working" addressWorkingLessonTitle "work_V"])]
    , sourcePools = [("first-contact",phraseItems),("actions",lexical "come_V" :| [lexical "work_V"])], sourceNamedItems = [], sourceIntents = intents
    , sourceTitle = languageTitle French, sourceGoal = sharedCourseGoal
    , sourceReviewRecipes = [ConstructionRecipe (ReviewFamilyId "singular-address") (AddressCases OnePerson [Familiar,Respectful] ["come_V","work_V"]) "address-coming"]
    , sourceGrammar = LearningGrammar, sourceUnitChecks = []
    }
  where
    episode occurrence title verb = (withLessonHelp "explain.address" addressHelp ["address"] $ introLesson occurrence title (lexical verb :| [])
        ([(key,Task (Communication (AddressTask objective (AddressCase OnePerson convention verb) mode))) |
            (key,objective,convention,mode) <- [("recognize-familiar",RecognizeAddress,Familiar,Recognition),("recognize-respectful",RecognizeAddress,Respectful,Recognition),("produce-familiar",ProduceAddress,Familiar,MentalRecall),("produce-respectful",ProduceAddress,Respectful,MentalRecall)]])){lessonCues=OnlyCues (English :| [German])}

addressComingLessonTitle :: Localized
addressComingLessonTitle = localized
        ((English, "Are you coming?") :|
        [(German, "Kommst du?")])

addressWorkingLessonTitle :: Localized
addressWorkingLessonTitle = localized
        ((English, "Are you working?") :|
        [(German, "Arbeitest du?")])

addressUnitTitle :: Localized
addressUnitTitle = localized
        ((English, "Addressing one person") :|
        [(German, "Eine Person ansprechen")])

addressGoal :: Localized
addressGoal = localized
        ((English, "Ask a conversational question using familiar or formal address.") :|
        [(German, "Eine Frage im Gespräch mit vertrauter oder förmlicher Anrede stellen.")])

addressHelp :: Localized
addressHelp = localized
        ((English, "With one person, tu is familiar and vous more formal or distant. Tu can be polite too. Choose according to your relationship and local custom, and use the matching verb form. In conversation, rising intonation can turn statement word order into a question with either pronoun.") :|
        [(German, "Bei einer Person entspricht tu etwa du, vous etwa Sie. Auch tu kann höflich sein. Achte auf eure Beziehung, die örtlichen Gepflogenheiten und die passende Verbform. Im Gespräch macht steigende Intonation bei beiden Anreden auch einen Aussagesatz zur Frage.")])
