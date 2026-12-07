module Palaver.Content.Curriculum.Shared (
    phraseItems, animalItems, objectItems, propertyItems, phrasePool, nounPool, greetingMatch, intents,
    introduceStep, introLesson, contactLesson, withEverydayReplies, animalLesson, objectLesson, descriptionLesson, NounTeaching (..),
    withLessonHelp, languageTitle, sharedCourseGoal, contactUnitTitle, contactGoal,
    thingsUnitTitle, thingsGoal, descriptionsUnitTitle, descriptionsGoal, intentsWith,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Palaver.Content.Course
import Palaver.Content.Vocabulary
import Palaver.Content.Communication
import Palaver.Content.Communication.Response
import Palaver.Content.Communication.Material
import Palaver.Language (Language (..), selectorLanguages)
import Palaver.Copy (languageName)

phraseItems, animalItems, objectItems, propertyItems :: NonEmpty VocabId
phraseItems = lexical "Greeting_Phrase" :| map lexical ["Leaving_Phrase","Gratitude_Phrase","ThanksResponse_Phrase","PoliteAttention_Phrase","Apology_Phrase"]
animalItems = lexical "fox_N" :| map lexical ["dog_N","cat_N"]
objectItems = lexical "car_N" :| map lexical ["house_N","book_N","apple_N"]
propertyItems = lexical "red_A" :| [lexical "cold_A"]
phrasePool, nounPool, greetingMatch :: [VocabId]
phrasePool = NE.toList phraseItems
nounPool = NE.toList (animalItems <> objectItems)
greetingMatch = map lexical ["Greeting_Phrase","Leaving_Phrase","Gratitude_Phrase"]
intents :: [(VocabId,Localized)]
intents = intentsWith attentionIntent apologyIntent

intentsWith :: Localized -> Localized -> [(VocabId,Localized)]
intentsWith attention apology = [(lexical "ThanksResponse_Phrase",thanksResponseIntent),(lexical "PoliteAttention_Phrase",attention),(lexical "Apology_Phrase",apology)]

introLesson :: LessonId -> Localized -> NonEmpty VocabId -> [(StepId,LessonStep)] -> LessonSource
introLesson ident title (first :| rest) following = lessonSource ExtraLesson ident title
    (introduceStep first :| (map introduceStep rest <> following))

introduceStep :: VocabId -> (StepId, LessonStep)
introduceStep item = (StepId ("introduce:" <> vocabKey item), Introduce item)

contactLesson :: LessonSource
contactLesson = (introLesson "first-contact" contactUnitTitle phraseItems
    [("match-greetings",Task (MatchItems (map Word greetingMatch))),("say-hello",Task (Produce (Word (lexical "Greeting_Phrase")) StrictOrthography)),("say-goodbye",Task (Produce (Word (lexical "Leaving_Phrase")) StrictOrthography))]){lessonTrack=CourseLesson}

-- The questions mention a book, but only the yes/no replies are reviewed;
-- "book" isn't added to the learner's vocabulary.
withEverydayReplies :: CourseSource -> CourseSource
withEverydayReplies source = source
    { sourceUnits = (firstUnit{unitLessons=firstLesson :| (lesson:remainingLessons)}) :| remainingUnits
    , sourceReviewRecipes = sourceReviewRecipes source <>
        [ConstructionRecipe (ReviewFamilyId (responseObjectiveText objective))
            (ResponseCases objective Possession ["book_N"] MentalRecall) (lessonId lesson) | objective <- NE.toList objectives]
    , sourceUnitChecks = sourceUnitChecks source <> [(unitId firstUnit, phraseChecks <> replyChecks)]
    }
  where
    firstUnit :| remainingUnits = sourceUnits source
    firstLesson :| remainingLessons = unitLessons firstUnit
    objectives = ContextualReply Affirmative :| [ContextualReply Negative]
    reply objective = ResponseTask objective (ResponseCase Possession "book_N")
    study objective = (StepId (responseObjectiveText objective), Task (Communication (reply objective Study)))
    lesson = lessonSource CourseLesson "everyday-replies" repliesLessonTitle (fmap study objectives)
    phraseChecks = fmap (\item -> (lessonId firstLesson, PhraseTask item TypedRecall)) phraseItems
    replyChecks = fmap (\objective -> (lessonId lesson, reply objective TypedRecall)) objectives

data NounTeaching = NounTeaching
    { nounExpression :: VocabId -> ExpressionSpec
    , nounOrthography :: ProductionOrthography
    , nounGloss :: Bool
    }

animalLesson :: NounTeaching -> Localized -> LessonSource
animalLesson target help = withLessonHelp "explain.articles" help ["articles"] $ withExamples [ExampleSpec (nounExpression target (lexical "fox_N")) (nounGloss target)] $ introLesson "things-one" thingsOneLessonTitle animalItems
    ([("match-animals",Task (MatchItems (map (nounExpression target) (NE.toList animalItems))))]
        <> articleTasks animalItems <> [("produce-fox",Task (Produce (nounExpression target (lexical "fox_N")) (nounOrthography target)))])
objectLesson :: NounTeaching -> Localized -> LessonSource
objectLesson target help = withLessonHelp "explain.articles" help [] $ withExamples [ExampleSpec (nounExpression target (lexical "house_N")) (nounGloss target)] $ introLesson "things-two" thingsTwoLessonTitle objectItems
    ([("match-objects",Task (MatchItems (map (nounExpression target) (NE.toList objectItems))))]
        <> articleTasks objectItems <> [("produce-house",Task (Produce (nounExpression target (lexical "house_N")) (nounOrthography target)))])
articleTasks :: NonEmpty VocabId -> [(StepId,LessonStep)]
articleTasks = map (\item -> (StepId ("article:" <> vocabKey item),Task (Article item))) . NE.toList
descriptionLesson :: Localized -> [ExampleSpec] -> [(StepId,LessonStep)] -> [(StepId,Text,Text)] -> LessonSource
descriptionLesson help examples practice descriptions =
    (withLessonHelp "explain.descriptions" help ["descriptions"] $ withExamples examples $
        introLesson "simple-descriptions" descriptionsUnitTitle propertyItems
            (practice <> [(key,Task (Describe (lexical noun) (lexical adjective) contexts))
                         | (key,noun,adjective) <- descriptions])){lessonRequires=["articles"]}
  where
    contexts = map lexical ["car_N","house_N"]

withLessonHelp :: Text -> Localized -> [Text] -> LessonSource -> LessonSource
withLessonHelp key value skills lesson = lesson{lessonHelp=lessonHelp lesson <> [HelpEntry key value []],lessonSkills=lessonSkills lesson <> skills}

withExamples :: [ExampleSpec] -> LessonSource -> LessonSource
withExamples examples lesson = lesson{lessonExamples=examples}

languageTitle :: Language -> Localized
languageTitle target = localized ((English, languageName English target) :| [(cue,languageName cue target) | cue <- selectorLanguages, cue /= English])

thanksResponseIntent :: Localized
thanksResponseIntent = localized
        ((English, "To reply to someone who has thanked you.") :|
        [(German, "Wenn sich jemand bedankt."),
         (Swedish, "Som svar på ett tack."),
         (Finnish, "Vastauksena kiitokseen."),
         (Czech, "Jako odpověď na poděkování."),
         (French, "Pour répondre à un remerciement."),
         (Mandarin, "回应别人的感谢。")])

contactUnitTitle :: Localized
contactUnitTitle = localized
        ((English, "First words") :|
        [(German, "Erste Wörter"),
         (Swedish, "De första orden"),
         (Finnish, "Ensimmäiset sanat"),
         (Czech, "První slova"),
         (French, "Premiers mots"),
         (Mandarin, "常用表达")])

repliesLessonTitle :: Localized
repliesLessonTitle = localized
        ((English, "Yes and no") :|
        [(German, "Ja und nein"),
         (Swedish, "Ja och nej"),
         (Finnish, "Myöntävä ja kieltävä vastaus"),
         (Czech, "Kladná a záporná odpověď"),
         (French, "Oui et non"),
         (Mandarin, "肯定和否定回答")])

thingsOneLessonTitle :: Localized
thingsOneLessonTitle = localized
        ((English, "Animals and articles") :|
        [(German, "Tiere und Artikel"),
         (Swedish, "Djur och artiklar"),
         (Czech, "Zvířata a členy"),
         (French, "Animaux et articles"),
         (Mandarin, "动物与冠词")])

thingsTwoLessonTitle :: Localized
thingsTwoLessonTitle = localized
        ((English, "Things around us") :|
        [(German, "Dinge um uns herum"),
         (Swedish, "Saker omkring oss"),
         (Czech, "Věci kolem nás"),
         (French, "Les choses autour de nous"),
         (Mandarin, "身边的事物")])

descriptionsUnitTitle :: Localized
descriptionsUnitTitle = localized
        ((English, "Simple descriptions") :|
        [(German, "Einfache Beschreibungen"),
         (Swedish, "Enkla beskrivningar"),
         (Czech, "Jednoduché popisy"),
         (French, "Descriptions simples"),
         (Mandarin, "简单描述")])

attentionIntent :: Localized
attentionIntent = localized
        ((English, "To get someone’s attention.") :|
        [(German, "Um Aufmerksamkeit zu bitten."),
         (Swedish, "För att få någons uppmärksamhet."),
         (Finnish, "Kun haluat kiinnittää jonkun huomion."),
         (Czech, "Když chcete někoho oslovit."),
         (French, "Pour attirer l’attention de quelqu’un."),
         (Mandarin, "引起对方的注意。")])

apologyIntent :: Localized
apologyIntent = localized
        ((English, "To apologize.") :|
        [(German, "Um sich zu entschuldigen."),
         (Swedish, "För att be om ursäkt."),
         (Finnish, "Kun pyydät anteeksi."),
         (Czech, "Když se chcete omluvit."),
         (French, "Pour s’excuser."),
         (Mandarin, "表达歉意。")])

contactGoal :: Localized
contactGoal = localized
        ((English, "Greet, thank and apologize.") :|
        [(German, "Begrüßen, danken und sich entschuldigen."),
         (Swedish, "Hälsa, tacka och be om ursäkt."),
         (Finnish, "Tervehdi, kiitä ja pyydä anteeksi."),
         (Czech, "Pozdravit, poděkovat a omluvit se."),
         (French, "Saluer, remercier et s’excuser."),
         (Mandarin, "问候、感谢和道歉。")])

thingsUnitTitle :: Localized
thingsUnitTitle = localized
        ((English, "Familiar things") :|
        [(German, "Vertraute Dinge"),
         (Swedish, "Bekanta saker"),
         (Czech, "Známé věci"),
         (French, "Objets familiers"),
         (Mandarin, "熟悉的事物")])

thingsGoal :: Localized
thingsGoal = localized
        ((English, "Name things using the right article.") :|
        [(German, "Dinge mit dem passenden Artikel benennen."),
         (Swedish, "Benämn saker med rätt artikel."),
         (Czech, "Pojmenovat věci se správným členem."),
         (French, "Nommer les choses avec le bon article."),
         (Mandarin, "用正确的冠词说出事物的名称。")])

descriptionsGoal :: Localized
descriptionsGoal = localized
        ((English, "Describe an object in a sentence.") :|
        [(German, "Einen Gegenstand in einem Satz beschreiben."),
         (Swedish, "Beskriv en sak med en mening."),
         (Czech, "Popsat věc celou větou."),
         (French, "Décrire un objet en une phrase."),
         (Mandarin, "用完整的句子描述事物。")])

sharedCourseGoal :: Localized
sharedCourseGoal = localized
        ((English, "First words for everyday life.") :|
        [(German, "Erste Wörter für den Alltag."),
         (Swedish, "De första orden för vardagen."),
         (Finnish, "Ensimmäiset sanat arkeen."),
         (Czech, "První slova pro každodenní život."),
         (French, "Les premiers mots du quotidien."),
         (Mandarin, "学习日常生活中的常用表达。")])
