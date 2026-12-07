module Palaver.Content.Curriculum.Mandarin (course) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared
import Palaver.Content.Communication
import Palaver.Content.Communication.Response
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary
import Palaver.GF.Resources (GrammarId (..))
import Palaver.Script.Character

course :: CourseSource
course = withEverydayReplies $ CourseSource
    { sourceId = "mandarin-writing", sourceTarget = Mandarin, sourceDefaultCue = English, sourceCues = English :| [German,Swedish,Finnish,Czech,French]
    , sourceUnits = UnitSource "phrasebook" mandarinContactTitle mandarinContactGoal (withPinyin phrases :| [writing]) :|
        [UnitSource "positive-responses" responsesUnitTitle responsesGoal
        (echoLesson "echo-possession" echoPossessionLessonTitle Possession ("book_N" :| []) :|
        [echoLesson "echo-more-things" echoMoreThingsLessonTitle Possession ("apple_N" :| [])
        ,echoLesson "echo-membership" echoMembershipLessonTitle Membership ("student_N" :| [])
        ,echoLesson "echo-property" echoPropertyLessonTitle Property ("tired_A" :| ["cold_A"])])]
    , sourcePools = [("first-contact",phraseItems),("response-things",lexical "book_N" :| [lexical "apple_N"]),("response-people",lexical "student_N" :| []),("response-properties",lexical "tired_A" :| [lexical "cold_A"])]
    , sourceNamedItems = [], sourceIntents = intentsWith mandarinAttention mandarinApology
    , sourceTitle = mandarinTitle, sourceGoal = mandarinGoal
    , sourceReviewRecipes =
        [ConstructionRecipe (ReviewFamilyId "possession-echo") (ResponseCases ShortEcho Possession ["book_N","apple_N"] TypedRecall) "echo-possession"
        ,ConstructionRecipe (ReviewFamilyId "membership-echo") (ResponseCases ShortEcho Membership ["student_N"] TypedRecall) "echo-membership"
        ,ConstructionRecipe (ReviewFamilyId "property-echo") (ResponseCases ShortEcho Property ["tired_A","cold_A"] TypedRecall) "echo-property"
        ,WritingRecipe phrasePool "phrasebook-writing" ["writing"]]
    , sourceGrammar = LearningGrammar, sourceUnitChecks = []
    }
  where
    phrases = (introLesson "first-contact" mandarinContactTitle phraseItems [("match-greetings",Task (MatchItems (map Word greetingMatch)))]){lessonTrack=CourseLesson}
    writing = withLessonHelp "explain.writing" writingHelp ["writing"] $ lessonSource ExtraLesson "phrasebook-writing" writingLessonTitle
        ((StepId ("write:" <> unScriptCharacterRef (characterRef '你')),Task (WriteCharacter (characterRef '你'))) :|
        [(StepId ("write:" <> unScriptCharacterRef (characterRef c)),Task (WriteCharacter (characterRef c))) | c <- "好再见谢不客气请问对起"])
    withPinyin = withLessonHelp "explain.pinyin" pinyinHelp []

echoLesson :: LessonId -> Localized -> ResponseSchema -> NonEmpty Text -> LessonSource
echoLesson occurrence title schema items = (withLessonHelp "explain.pinyin" pinyinHelp [] $ introLesson occurrence title (fmap lexical items)
    (concat [[(StepId ("study:" <> item),Task (Communication (selected item Study))),(StepId ("echo:" <> item),Task (Communication (selected item TypedRecall)))] | item <- NE.toList items])){lessonCues=OnlyCues (English :| [])}
  where selected item mode = ResponseTask ShortEcho (ResponseCase schema item) mode

echoPossessionLessonTitle :: Localized
echoPossessionLessonTitle = localized
        ((English, "Having a book") :|
        [])

echoMoreThingsLessonTitle :: Localized
echoMoreThingsLessonTitle = localized
        ((English, "Another possession question") :|
        [])

echoMembershipLessonTitle :: Localized
echoMembershipLessonTitle = localized
        ((English, "Are you a student?") :|
        [])

echoPropertyLessonTitle :: Localized
echoPropertyLessonTitle = localized
        ((English, "Feeling tired or cold") :|
        [])

pinyinHelp :: Localized
pinyinHelp = localized
        ((English, "Pinyin shows pronunciation with Latin letters and tone marks; unmarked syllables have a neutral tone. Third-tone marks stay written: nǐ hǎo is pronounced ní hǎo, and hěn lěng sounds hén lěng. Here the changed tone of 不 is shown as bú before a fourth tone, as in bú kèqi. Pinyin is a guide, not English spelling.") :|
        [(German, "Pinyin zeigt die Aussprache mit lateinischen Buchstaben und Tonzeichen. Silben ohne Tonzeichen haben hier den neutralen Ton. Der dritte Ton bleibt geschrieben: nǐ hǎo klingt wie ní hǎo, hěn lěng wie hén lěng. Vor dem vierten Ton schreiben wir bú, etwa in bú kèqi."),
         (Swedish, "Pinyin visar uttalet med latinska bokstäver och tontecken. En stavelse utan tontecken har neutral ton. Tredje tonen skrivs kvar: nǐ hǎo uttalas ní hǎo och hěn lěng uttalas hén lěng. Före fjärde tonen skriver vi bú, som i bú kèqi."),
         (Finnish, "Pinyin näyttää ääntämyksen latinalaisin kirjaimin ja toonimerkein. Ilman toonimerkkiä tavu on neutraali. Kolmas tooni säilyy kirjoitusasussa: nǐ hǎo ääntyy ní hǎo ja hěn lěng ääntyy hén lěng. Ennen neljättä toonia kirjoitamme bú, kuten ilmauksessa bú kèqi."),
         (Czech, "Pinyin zachycuje výslovnost latinkou a tónovými značkami. Slabika bez značky má neutrální tón. Třetí tón zůstává v zápisu: nǐ hǎo se vyslovuje ní hǎo a hěn lěng jako hén lěng. Před čtvrtým tónem píšeme bú, například v bú kèqi."),
         (French, "Le pinyin indique la prononciation avec des lettres latines et des marques de ton. Une syllabe sans marque a un ton neutre. Le troisième ton reste écrit : nǐ hǎo se prononce ní hǎo et hěn lěng se prononce hén lěng. Devant le quatrième ton, nous écrivons bú, comme dans bú kèqi.")])

writingHelp :: Localized
writingHelp = localized
        ((English, "Trace each character in stroke order. If you miss a stroke, watch how it is drawn and try it again. After this lesson, you can practise writing from memory.") :|
        [(German, "Ziehe die Striche jedes Zeichens in der richtigen Reihenfolge nach. Nach einem Fehler siehst du, wie der Strich gezeichnet wird. Versuche ihn noch einmal. Nach dieser Lektion kannst du das Schreiben aus dem Gedächtnis üben."),
         (Swedish, "Följ strecken i varje tecken i rätt ordning. Om ett streck blir fel får du se hur det skrivs. Försök sedan igen. Efter lektionen kan du öva på att skriva ur minnet."),
         (Finnish, "Jäljennä jokainen merkki veto kerrallaan oikeassa järjestyksessä. Jos veto menee väärin, näet, miten se piirretään. Kokeile samaa vetoa uudelleen. Oppitunnin jälkeen voit harjoitella merkkien kirjoittamista muistista."),
         (Czech, "Obtahujte každý znak ve správném pořadí tahů. Pokud se tah nepovede, sledujte, jak se píše, a zkuste ho znovu. Po dokončení lekce můžete procvičovat psaní zpaměti."),
         (French, "Repassez sur chaque caractère en suivant l’ordre des traits. Si vous manquez un trait, regardez son tracé et réessayez. Après cette leçon, vous pourrez vous entraîner à écrire de mémoire.")])

mandarinContactTitle :: Localized
mandarinContactTitle = localized
        ((English, "First contact") :|
        [(German, "Erste Wörter"),
         (Swedish, "De första orden"),
         (Finnish, "Ensimmäiset sanat"),
         (Czech, "První slova"),
         (French, "Premiers mots")])

mandarinContactGoal :: Localized
mandarinContactGoal = localized
        ((English, "Greet, thank, apologize and begin a polite question.") :|
        [(German, "Begrüßen, danken und sich entschuldigen."),
         (Swedish, "Hälsa, tacka och be om ursäkt."),
         (Finnish, "Tervehdi, kiitä ja pyydä anteeksi."),
         (Czech, "Pozdravit, poděkovat a omluvit se."),
         (French, "Saluer, remercier et s’excuser.")])

mandarinTitle :: Localized
mandarinTitle = localized
        ((English, "Mandarin: replies, phrases & writing") :|
        [(German, "Mandarin"),
         (Swedish, "Mandarin"),
         (Finnish, "Mandariinikiina"),
         (Czech, "Mandarínština"),
         (French, "Mandarin")])

mandarinGoal :: Localized
mandarinGoal = localized
        ((English, "Answer simple questions, use everyday phrases and write their characters.") :|
        [(German, "Erste Wörter für den Alltag."),
         (Swedish, "De första orden för vardagen."),
         (Finnish, "Ensimmäiset sanat arkeen."),
         (Czech, "První slova pro každodenní život."),
         (French, "Les premiers mots du quotidien.")])

mandarinAttention :: Localized
mandarinAttention = localized
        ((English, "To begin a polite question, rather than ask someone to move aside.") :|
        [(German, "Um höflich eine Frage einzuleiten."),
         (Swedish, "För att inleda en artig fråga."),
         (Finnish, "Kohteliaan kysymyksen alkuun."),
         (Czech, "Na začátku zdvořilé otázky."),
         (French, "Pour introduire une question polie.")])

mandarinApology :: Localized
mandarinApology = localized
        ((English, "To apologize for a mistake or inconvenience.") :|
        [(German, "Um sich für einen Fehler oder eine Unannehmlichkeit zu entschuldigen."),
         (Swedish, "För att be om ursäkt för ett misstag eller besvär."),
         (Finnish, "Kun pyydät anteeksi virhettä tai aiheuttamaasi vaivaa."),
         (Czech, "Když se omlouváte za chybu nebo nepříjemnost."),
         (French, "Pour s’excuser d’une erreur ou d’un désagrément.")])

responsesUnitTitle :: Localized
responsesUnitTitle = localized
        ((English, "Positive replies in context") :|
        [])

responsesGoal :: Localized
responsesGoal = localized
        ((English, "Answer simple questions with the appropriate short positive reply.") :|
        [])

writingLessonTitle :: Localized
writingLessonTitle = localized
        ((English, "Write the characters") :|
        [(German, "Die Schriftzeichen schreiben"),
         (Swedish, "Skriv tecknen"),
         (Finnish, "Kirjoita merkit"),
         (Czech, "Psaní znaků"),
         (French, "Écrire les caractères")])
