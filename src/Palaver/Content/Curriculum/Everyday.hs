module Palaver.Content.Curriculum.Everyday (withEveryday) where

import Palaver.Language
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Curriculum.Shared (introduceStep)
import Palaver.Content.Curriculum.Grammar
import Palaver.Content.Vocabulary
import Palaver.GF.Resources (GrammarId (EverydayGrammar))

type EverydayUnit = Unit ReviewedLesson Localized

data ReviewedLesson = ReviewedLesson
    { definition :: LessonSource
    , reviews :: [ReviewRecipe]
    , namedForms :: [(Text, Text)]
    }

withEveryday :: CourseSource -> CourseSource
withEveryday source = source
    { sourceNamedItems = sourceNamedItems source <>
        [(key, (EverydayGrammar, expr)) | lesson <- lessons, (key, expr) <- namedForms lesson]
    , sourceUnits = firstUnit :| (definitions <> remainingUnits)
    , sourceReviewRecipes = sourceReviewRecipes source <> concatMap reviews lessons
    , sourceUnitChecks = sourceUnitChecks source <>
        [(unitId unit, tasks) | unit <- definitions, Just tasks <- [checkTasks unit]]
    -- The German and French words for "university student" also mean "student",
    -- a separate item, so those cues get a usage note. The other cues distinguish
    -- the two (Mandarin: 大学生, 学生) and leave the note empty.
    , sourceIntents = sourceIntents source <> [(NamedItem "university-student",universityStudentIntent)]
    }
  where
    firstUnit :| remainingUnits = sourceUnits source
    units = [conversationUnit,personalUnit,cafeUnit (sourceTarget source),placesUnit,shoppingUnit (sourceTarget source),timeUnit,practicalUnit]
    lessons = concatMap (NE.toList . unitLessons) units
    definitions = [unit{unitLessons=fmap definition (unitLessons unit)} | unit <- units]

-- Unit-check questions keep lesson order. A reply task shows the question it
-- answers as context, so that question has to come first or the reply would
-- give its answer away.
checkTasks :: UnitSource -> Maybe (NonEmpty (LessonId, CommunicationTask))
checkTasks unit = NE.nonEmpty
    [(lessonId lesson, task) | lesson <- NE.toList (unitLessons unit)
    , (_, Task (Communication task@(EverydayTask _ TypedRecall))) <- NE.toList (lessonSteps lesson)]

reviewedLesson :: LessonSource -> NonEmpty EverydayCase -> ReviewedLesson
reviewedLesson lesson cases = ReviewedLesson lesson
    [ConstructionRecipe (ReviewFamilyId (everydaySkill (NE.head family))) (EverydayCases (NE.toList family) TypedRecall) (lessonId lesson)
    | family <- NE.groupAllWith everydaySkill (NE.toList cases)] []

-- Add an introduction step for each word at the start of the lesson. The words
-- are curated citation forms, not taken from the replies, which inflect them for
-- their construction (the Finnish origin reply uses the elative, the Czech
-- language reply an adverb).
withWords :: ReviewedLesson -> [(Text, Text)] -> ReviewedLesson
withWords content wordsTaught = content
    { definition = lesson{lessonSteps=NE.prependList introductions (lessonSteps lesson)}
    , namedForms = namedForms content <> wordsTaught
    }
  where
    lesson = definition content
    introductions = [introduceStep (NamedItem key) | (key, _) <- wordsTaught]

-- A phrase enters the vocabulary at its study step and shares the review
-- card for its everyday skill.
withPhrases :: ReviewedLesson -> [(Text, EverydayCase)] -> ReviewedLesson
withPhrases content phrases = content
    { definition = lesson{lessonPhraseIntroductions=lessonPhraseIntroductions lesson <>
        [(fst (everydayStep selected Study), NamedItem key, ReviewFamilyId (everydaySkill selected)) | (key, selected) <- phrases]}
    , namedForms = namedForms content <> [(key, modelForm (caseForms selected)) | (key, selected) <- phrases]
    }
  where lesson = definition content

everydayLesson :: LessonId -> Localized -> NonEmpty EverydayCase -> ReviewedLesson
everydayLesson key title cases = reviewedLesson (lessonSource CourseLesson key title steps) cases
  where
    steps = do
        selected <- cases
        everydayStep selected Study :| [everydayStep selected TypedRecall]

practicalUnit :: EverydayUnit
practicalUnit = UnitSource "practical" practicalUnitTitle practicalGoal $
    everydayLesson "hotel-room" hotelRoomLessonTitle (RequestRoom One :| [RequestRoom Two]) :|
    [ everydayLesson "everyday-help" everydayHelpLessonTitle (RequestHelp :| [])
        `withPhrases` [("ask-for-help",RequestHelp)] ]

timeUnit :: EverydayUnit
timeUnit = UnitSource "time" timeUnitTitle timeGoal $
    everydayLesson "clock" clockLessonTitle (AskClock :| [TellClock MorningNine, TellClock AfternoonThree])
        `withPhrases` [("ask-time",AskClock)] :|
    [ everydayLesson "meeting-day" meetingDayLessonTitle (AskMeetingDay :| [GiveMeetingDay Monday, GiveMeetingDay Tuesday])
        `withWords` [("monday","WeekdayLabel Monday"), ("tuesday","WeekdayLabel Tuesday")]
    , everydayLesson "meeting-time" meetingTimeLessonTitle (AskMeetingTime :| [GiveMeetingTime MorningNine, GiveMeetingTime AfternoonThree])
    , everydayLesson "meeting-place" meetingPlaceLessonTitle (AskMeetingPlace :| [GiveMeetingPlace Station, GiveMeetingPlace Hotel]) ]

identificationLesson :: ReviewedLesson
identificationLesson = reviewedLesson (lessonSource CourseLesson "identification" identificationLessonTitle steps) (examples <> recombinations)
  where
    examples = IdentifyItem CloseBy Apple :| [IdentifyItem OverThere TravelTicket]
    recombinations = IdentifyItem OverThere Apple :| [IdentifyItem CloseBy TravelTicket]
    steps = (examples >>= \selected -> everydayStep selected Study :| [everydayStep selected TypedRecall])
        <> fmap (`everydayStep` TypedRecall) recombinations

shoppingUnit :: Language -> EverydayUnit
shoppingUnit target = UnitSource "shopping" shoppingUnitTitle shoppingGoal $
    reviewedLesson (quantityLesson target) quantityCases
        `withWords` [("travel-ticket","ItemName TravelTicket")] :|
    [ everydayLesson "prices" pricesLessonTitle
        (AskPrice One Apple :| [AskPrice Two TravelTicket, GivePrice One Apple OneEuro, GivePrice One Apple TwoEuros,
            GivePrice Two TravelTicket FiveEuros, GivePrice Two TravelTicket TenEuros])
    , identificationLesson ]

placesUnit :: EverydayUnit
placesUnit = UnitSource "places" placesUnitTitle placesGoal $
    everydayLesson "locations" locationsLessonTitle
        (AskLocation Station :| [AskLocation Toilet, GiveLocation Hotel Here, GiveLocation Hotel (Near Station),
            GiveLocation Toilet Here, GiveLocation Toilet (Near Station)])
        `withWords` [("railway-station","PlaceLabel Station"), ("hotel","PlaceLabel Hotel"), ("toilets","PlaceLabel Toilet")] :|
    [ everydayLesson "destinations" destinationsLessonTitle (GiveDestination Station :| [GiveDestination Hotel])
    , everydayLesson "transport" transportLessonTitle (AskTransport :| [TravelBy Bus, TravelBy Train])
        `withWords` [("bus","TransportLabel Bus"), ("train","TransportLabel Train")] ]

cafeUnit :: Language -> EverydayUnit
cafeUnit target = UnitSource "cafe" cafeUnitTitle cafeGoal $
    everydayLesson "cafe-orders" cafeOrdersLessonTitle
        (RequestDrink (Serving Glass Water) :| [RequestDrink (Serving Cup Tea), RequestDrink (Serving Cup Coffee)])
        `withWords` [("water","DrinkLabel Water"), ("tea","DrinkLabel Tea"), ("coffee","DrinkLabel Coffee")] :|
    [ reviewedLesson (availabilityLesson target)
        (AskAvailability Tea :| [AskAvailability Coffee, ReplyAvailability Available Tea, ReplyAvailability Unavailable Tea, ReplyAvailability Available Coffee])
    , reviewedLesson (preferenceLesson target)
        (ExpressPreference Likes Coffee :| [ExpressPreference DoesNotLike Coffee, ExpressPreference Likes Tea, ExpressPreference DoesNotLike Tea])
    , everydayLesson "cafe-bill" cafeBillLessonTitle (RequestBill :| [])
        `withPhrases` [("ask-for-bill",RequestBill)] ]

conversationUnit :: EverydayUnit
conversationUnit = UnitSource "conversation" conversationUnitTitle conversationGoal $
    everydayLesson "name-exchange" nameExchangeLessonTitle (AskName :| [GiveName Lina, GiveName Omar])
        `withPhrases` [("ask-name",AskName)] :|
    [ everydayLesson "conversation-repair" conversationRepairLessonTitle (AskToRepeat :| [AskToSlowDown])
        `withPhrases` [("ask-to-repeat",AskToRepeat), ("ask-to-slow-down",AskToSlowDown)] ]

personalUnit :: EverydayUnit
personalUnit = UnitSource "about-you" aboutYouUnitTitle aboutYouGoal $
    everydayLesson "origin" originLessonTitle (AskOrigin :| [GiveOrigin Finland, GiveOrigin Germany])
        `withWords` [("finland","CountryLabel Finland"), ("germany","CountryLabel Germany")] :|
    [ everydayLesson "residence" residenceLessonTitle (AskResidence :| [GiveResidence Helsinki, GiveResidence Berlin])
        `withWords` [("helsinki","CityLabel Helsinki"), ("berlin","CityLabel Berlin")]
    , everydayLesson "spoken-languages" spokenLanguagesLessonTitle
        (AskLanguages :| [SpeakLanguage FinnishLanguage, SpeakLanguage GermanLanguage, SpeakLanguage EnglishLanguage])
        `withWords` [("finnish-language","LanguageLabel FinnishLanguage"), ("german-language","LanguageLabel GermanLanguage"), ("english-language","LanguageLabel EnglishLanguage")]
    , everydayLesson "work-and-studies" workAndStudiesLessonTitle (AskRole :| [GiveRole Student, GiveRole Teacher])
        `withWords` [("university-student","RoleLabel Student"), ("teacher","RoleLabel Teacher")]
    , everydayLesson "interests" interestsLessonTitle (AskInterests :| [EnjoyActivity Reading, EnjoyActivity Walking])
        `withWords` [("reading","ActivityLabel Reading"), ("walking","ActivityLabel Walking")] ]

universityStudentIntent :: Localized
universityStudentIntent = localized
        ((English, "") :|
        [(German, "An einer Hochschule."),
         (Swedish, ""),
         (Finnish, ""),
         (Czech, ""),
         (French, "À l’université."),
         (Mandarin, "")])

practicalUnitTitle :: Localized
practicalUnitTitle = localized
        ((English, "Practical requests") :|
        [(German, "Praktische Bitten"),
         (Swedish, "Praktiska önskemål"),
         (Finnish, "Käytännön pyyntöjä"),
         (Czech, "Praktické žádosti"),
         (French, "Demandes pratiques"),
         (Mandarin, "实用请求")])

practicalGoal :: Localized
practicalGoal = localized
        ((English, "Ask for a hotel room and everyday help.") :|
        [(German, "Um ein Hotelzimmer und um Hilfe im Alltag bitten."),
         (Swedish, "Be om ett hotellrum och hjälp i vardagen."),
         (Finnish, "Pyydä hotellihuonetta ja apua arjessa."),
         (Czech, "Požádat o hotelový pokoj a o pomoc v běžných situacích."),
         (French, "Demander une chambre d’hôtel et de l’aide au quotidien."),
         (Mandarin, "提出订房要求，寻求日常帮助。")])

hotelRoomLessonTitle :: Localized
hotelRoomLessonTitle = localized
        ((English, "A hotel room") :|
        [(German, "Ein Hotelzimmer"),
         (Swedish, "Ett hotellrum"),
         (Finnish, "Hotellihuone"),
         (Czech, "Hotelový pokoj"),
         (French, "Une chambre d’hôtel"),
         (Mandarin, "酒店订房")])

everydayHelpLessonTitle :: Localized
everydayHelpLessonTitle = localized
        ((English, "Asking for help") :|
        [(German, "Um Hilfe bitten"),
         (Swedish, "Be om hjälp"),
         (Finnish, "Avun pyytäminen"),
         (Czech, "Žádost o pomoc"),
         (French, "Demander de l’aide"),
         (Mandarin, "寻求帮助")])

timeUnitTitle :: Localized
timeUnitTitle = localized
        ((English, "Time and plans") :|
        [(German, "Zeit und Pläne"),
         (Swedish, "Tid och planer"),
         (Finnish, "Aika ja suunnitelmat"),
         (Czech, "Čas a plány"),
         (French, "Heures et projets"),
         (Mandarin, "时间与计划")])

timeGoal :: Localized
timeGoal = localized
        ((English, "Talk about times and arrangements.") :|
        [(German, "Über Uhrzeiten und Verabredungen sprechen."),
         (Swedish, "Prata om tider och planer."),
         (Finnish, "Puhu ajoista ja suunnitelmista."),
         (Czech, "Mluvit o čase a plánech."),
         (French, "Parler d’heures et de rendez-vous."),
         (Mandarin, "谈论时间和安排。")])

clockLessonTitle :: Localized
clockLessonTitle = localized
        ((English, "What time is it?") :|
        [(German, "Wie spät ist es?"),
         (Swedish, "Vad är klockan?"),
         (Finnish, "Paljonko kello on?"),
         (Czech, "Kolik je hodin?"),
         (French, "Quelle heure est-il ?"),
         (Mandarin, "现在几点？")])

meetingDayLessonTitle :: Localized
meetingDayLessonTitle = localized
        ((English, "Which day are we meeting?") :|
        [(German, "An welchem Tag treffen wir uns?"),
         (Swedish, "Vilken dag ses vi?"),
         (Finnish, "Minä päivänä tapaamme?"),
         (Czech, "Který den se sejdeme?"),
         (French, "Quel jour nous retrouvons-nous ?"),
         (Mandarin, "我们哪天见面？")])

meetingTimeLessonTitle :: Localized
meetingTimeLessonTitle = localized
        ((English, "What time are we meeting?") :|
        [(German, "Um wie viel Uhr treffen wir uns?"),
         (Swedish, "Vilken tid ses vi?"),
         (Finnish, "Mihin aikaan tapaamme?"),
         (Czech, "V kolik hodin se sejdeme?"),
         (French, "À quelle heure nous retrouvons-nous ?"),
         (Mandarin, "我们几点见面？")])

meetingPlaceLessonTitle :: Localized
meetingPlaceLessonTitle = localized
        ((English, "Where are we meeting?") :|
        [(German, "Wo treffen wir uns?"),
         (Swedish, "Var ses vi?"),
         (Finnish, "Missä tapaamme?"),
         (Czech, "Kde se sejdeme?"),
         (French, "Où nous retrouvons-nous ?"),
         (Mandarin, "我们在哪里见面？")])

identificationLessonTitle :: Localized
identificationLessonTitle = localized
        ((English, "This and that") :|
        [(German, "Das hier und das dort"),
         (Swedish, "Det här och det där"),
         (Finnish, "Tämä ja tuo"),
         (Czech, "Toto a tamto"),
         (French, "Identifier un objet"),
         (Mandarin, "这和那")])

shoppingUnitTitle :: Localized
shoppingUnitTitle = localized
        ((English, "Shopping") :|
        [(German, "Einkaufen"),
         (Swedish, "Handla"),
         (Finnish, "Ostoksilla"),
         (Czech, "Nakupování"),
         (French, "Faire des achats"),
         (Mandarin, "购物")])

shoppingGoal :: Localized
shoppingGoal = localized
        ((English, "Ask for what you need.") :|
        [(German, "Um das bitten, was man braucht."),
         (Swedish, "Be om det du behöver."),
         (Finnish, "Pyydä tarvitsemasi tuotteet."),
         (Czech, "Požádat o potřebné věci."),
         (French, "Demander ce dont on a besoin."),
         (Mandarin, "提出购买要求。")])

pricesLessonTitle :: Localized
pricesLessonTitle = localized
        ((English, "How much?") :|
        [(German, "Was kostet das?"),
         (Swedish, "Vad kostar det?"),
         (Finnish, "Paljonko maksaa?"),
         (Czech, "Kolik to stojí?"),
         (French, "Quel prix ?"),
         (Mandarin, "多少钱？")])

placesUnitTitle :: Localized
placesUnitTitle = localized
        ((English, "Getting around") :|
        [(German, "Unterwegs"),
         (Swedish, "Hitta rätt"),
         (Finnish, "Liikkuminen"),
         (Czech, "Na cestách"),
         (French, "Se déplacer"),
         (Mandarin, "出行")])

placesGoal :: Localized
placesGoal = localized
        ((English, "Find places and talk about your trip.") :|
        [(German, "Orte finden und über die eigene Reise sprechen."),
         (Swedish, "Hitta platser och berätta om din resa."),
         (Finnish, "Löydä paikkoja ja kerro matkastasi."),
         (Czech, "Najít místa a mluvit o své cestě."),
         (French, "Trouver des lieux et parler de son trajet."),
         (Mandarin, "寻找地点，谈论出行计划。")])

locationsLessonTitle :: Localized
locationsLessonTitle = localized
        ((English, "Where is it?") :|
        [(German, "Wo ist das?"),
         (Swedish, "Var ligger det?"),
         (Finnish, "Missä se on?"),
         (Czech, "Kde to je?"),
         (French, "Où est-ce ?"),
         (Mandarin, "在哪里？")])

destinationsLessonTitle :: Localized
destinationsLessonTitle = localized
        ((English, "Where you want to go") :|
        [(German, "Wohin du möchtest"),
         (Swedish, "Vart du vill åka"),
         (Finnish, "Minne haluat mennä?"),
         (Czech, "Kam chcete?"),
         (French, "Où voulez-vous aller ?"),
         (Mandarin, "你想去哪里？")])

transportLessonTitle :: Localized
transportLessonTitle = localized
        ((English, "How will you travel?") :|
        [(German, "Wie reist du?"),
         (Swedish, "Hur reser du?"),
         (Finnish, "Miten matkustat?"),
         (Czech, "Jak budete cestovat?"),
         (French, "Comment voyagerez-vous ?"),
         (Mandarin, "你怎么去？")])

cafeUnitTitle :: Localized
cafeUnitTitle = localized
        ((English, "At a café") :|
        [(German, "Im Café"),
         (Swedish, "På kafé"),
         (Finnish, "Kahvilassa"),
         (Czech, "V kavárně"),
         (French, "Au café"),
         (Mandarin, "在咖啡馆")])

cafeGoal :: Localized
cafeGoal = localized
        ((English, "Order drinks and ask for the bill.") :|
        [(German, "Getränke bestellen und um die Rechnung bitten."),
         (Swedish, "Beställ drycker och be om notan."),
         (Finnish, "Tilaa juomia ja pyydä lasku."),
         (Czech, "Objednat si nápoje a požádat o účet."),
         (French, "Commander des boissons et demander l’addition."),
         (Mandarin, "点饮料并请求结账。")])

cafeOrdersLessonTitle :: Localized
cafeOrdersLessonTitle = localized
        ((English, "Order a drink") :|
        [(German, "Ein Getränk bestellen"),
         (Swedish, "Beställ en dryck"),
         (Finnish, "Tilaa juoma"),
         (Czech, "Objednejte si nápoj"),
         (French, "Commandez une boisson"),
         (Mandarin, "点饮料")])

cafeBillLessonTitle :: Localized
cafeBillLessonTitle = localized
        ((English, "Ask for the bill") :|
        [(German, "Um die Rechnung bitten"),
         (Swedish, "Be om notan"),
         (Finnish, "Pyydä lasku"),
         (Czech, "Požádejte o účet"),
         (French, "Demandez l’addition"),
         (Mandarin, "请求结账")])

conversationUnitTitle :: Localized
conversationUnitTitle = localized
        ((English, "In conversation") :|
        [(German, "Im Gespräch"),
         (Swedish, "I samtal"),
         (Finnish, "Keskustelussa"),
         (Czech, "Při rozhovoru"),
         (French, "En conversation"),
         (Mandarin, "交谈")])

conversationGoal :: Localized
conversationGoal = localized
        ((English, "Exchange names and ask for clearer speech.") :|
        [(German, "Sich vorstellen und um klareres Sprechen bitten."),
         (Swedish, "Presentera dig och be om tydligare tal."),
         (Finnish, "Esittäydy ja pyydä selkeämpää puhetta."),
         (Czech, "Představit se a požádat o srozumitelnější řeč."),
         (French, "Se présenter et demander de parler plus clairement."),
         (Mandarin, "互相介绍名字，并请对方说得更清楚。")])

nameExchangeLessonTitle :: Localized
nameExchangeLessonTitle = localized
        ((English, "Names") :|
        [(German, "Namen"),
         (Swedish, "Namn"),
         (Finnish, "Nimet"),
         (Czech, "Jména"),
         (French, "Les noms"),
         (Mandarin, "名字")])

conversationRepairLessonTitle :: Localized
conversationRepairLessonTitle = localized
        ((English, "Please say it again") :|
        [(German, "Bitte noch einmal"),
         (Swedish, "Säg det igen"),
         (Finnish, "Sano uudelleen"),
         (Czech, "Ještě jednou, prosím"),
         (French, "Encore une fois"),
         (Mandarin, "请再说一遍")])

aboutYouUnitTitle :: Localized
aboutYouUnitTitle = localized
        ((English, "About you") :|
        [(German, "Über dich"),
         (Swedish, "Om dig"),
         (Finnish, "Tietoja sinusta"),
         (Czech, "O vás"),
         (French, "À propos de vous"),
         (Mandarin, "关于你")])

aboutYouGoal :: Localized
aboutYouGoal = localized
        ((English, "Talk about yourself.") :|
        [(German, "Über sich selbst sprechen."),
         (Swedish, "Berätta om dig själv."),
         (Finnish, "Kerro itsestäsi."),
         (Czech, "Mluvit o sobě."),
         (French, "Parler de soi."),
         (Mandarin, "介绍自己。")])

originLessonTitle :: Localized
originLessonTitle = localized
        ((English, "Where are you from?") :|
        [(German, "Woher kommst du?"),
         (Swedish, "Varifrån kommer du?"),
         (Finnish, "Mistä olet?"),
         (Czech, "Odkud jste?"),
         (French, "D’où venez-vous ?"),
         (Mandarin, "你来自哪里？")])

residenceLessonTitle :: Localized
residenceLessonTitle = localized
        ((English, "Where do you live?") :|
        [(German, "Wo wohnst du?"),
         (Swedish, "Var bor du?"),
         (Finnish, "Missä asut?"),
         (Czech, "Kde bydlíte?"),
         (French, "Où habitez-vous ?"),
         (Mandarin, "你住在哪里？")])

spokenLanguagesLessonTitle :: Localized
spokenLanguagesLessonTitle = localized
        ((English, "Languages you speak") :|
        [(German, "Sprachen sprechen"),
         (Swedish, "Språk du talar"),
         (Finnish, "Mitä kieliä puhut?"),
         (Czech, "Jakými jazyky mluvíte?"),
         (French, "Les langues que vous parlez"),
         (Mandarin, "你会说的语言")])

workAndStudiesLessonTitle :: Localized
workAndStudiesLessonTitle = localized
        ((English, "Work and studies") :|
        [(German, "Arbeit und Studium"),
         (Swedish, "Arbete och studier"),
         (Finnish, "Työ ja opinnot"),
         (Czech, "Práce a studium"),
         (French, "Travail et études"),
         (Mandarin, "工作与学业")])

interestsLessonTitle :: Localized
interestsLessonTitle = localized
        ((English, "Interests") :|
        [(German, "Interessen"),
         (Swedish, "Intressen"),
         (Finnish, "Kiinnostuksen kohteet"),
         (Czech, "Zájmy"),
         (French, "Centres d’intérêt"),
         (Mandarin, "兴趣")])
