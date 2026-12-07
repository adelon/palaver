{-# LANGUAGE DeriveAnyClass #-}

module Palaver.Content.Communication.Everyday.Case (
    Weekday (..), ClockTime (..), Pointing (..), EuroAmount (..), Quantity (..), ShopItem (..), Drink (..),
    Container (..), Serving (..), Availability (..), DrinkPreference (..), PersonalName (..), Country (..),
    City (..), SpokenLanguage (..), PersonalRole (..), LeisureActivity (..), Place (..), Location (..),
    Transport (..), EverydayCase (..), everydayVocabulary, roomForm, weekdayForm, clockText, clockForm, otherClock,
    shopItemTree, identificationForm, quantityForm, otherTransport, transportForm, locationTree, placeForm, locationForm,
    languageForm, otherLanguages, otherName, nameForm, everydaySkill,
    everydayCaseKey, oppositePreference, opposite, CueSource (..), EverydayForms (..), caseForms,
    preferenceForm, servingForm, availabilityReply, availabilityShort, everydayRequests,
    MeetingField (..), Punctuation (..), resolveCue, request,
) where

import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language (Mandarin))
import Data.Maybe (isJust)
import Data.Aeson (ToJSON)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary (VocabId (NamedItem), lexical)
import Palaver.GF.Resources

data MeetingField = MeetingDay | MeetingTime | MeetingPlace deriving stock (Eq, Ord, Show)
data Weekday = Monday | Tuesday deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data ClockTime = MorningNine | AfternoonThree deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Pointing = CloseBy | OverThere deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data EuroAmount = OneEuro | TwoEuros | FiveEuros | TenEuros deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Quantity = One | Two | Three deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data ShopItem = Apple | TravelTicket deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Drink = Water | Tea | Coffee deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Container = Glass | Cup deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Serving = Serving Container Drink deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Availability = Available | Unavailable deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data DrinkPreference = Likes | DoesNotLike deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data PersonalName = Lina | Omar deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Country = Finland | Germany deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data City = Helsinki | Berlin deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data SpokenLanguage = FinnishLanguage | GermanLanguage | EnglishLanguage deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data PersonalRole = Student | Teacher deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data LeisureActivity = Reading | Walking deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Place = Station | Hotel | Toilet deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Location = Here | Near Place deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data Transport = Bus | Train deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)
data EverydayCase = RequestRoom Quantity | RequestHelp
    | AskMeetingDay | GiveMeetingDay Weekday
    | AskMeetingTime | GiveMeetingTime ClockTime | AskMeetingPlace | GiveMeetingPlace Place
    | AskClock | TellClock ClockTime
    | IdentifyItem Pointing ShopItem
    | AskPrice Quantity ShopItem | GivePrice Quantity ShopItem EuroAmount
    | RequestQuantity Quantity ShopItem | RequestDrink Serving | AskAvailability Drink | ReplyAvailability Availability Drink
    | ExpressPreference DrinkPreference Drink | RequestBill
    | AskName | GiveName PersonalName | AskToRepeat | AskToSlowDown
    | AskOrigin | GiveOrigin Country | AskResidence | GiveResidence City
    | AskLanguages | SpeakLanguage SpokenLanguage
    | AskRole | GiveRole PersonalRole | AskInterests | EnjoyActivity LeisureActivity
    | AskLocation Place | GiveLocation Place Location
    | GiveDestination Place | AskTransport | TravelBy Transport
    deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (ToJSON)

-- Only the words that vary between cases. Names, numbers and the fixed
-- sentence frame are learned from the examples, not as vocabulary.
everydayVocabulary :: EverydayCase -> [VocabId]
everydayVocabulary selected = case selected of
    RequestDrink (Serving _ drink) -> [drinkWord drink]
    AskAvailability drink -> [drinkWord drink]
    ReplyAvailability _ drink -> [drinkWord drink]
    ExpressPreference _ drink -> [drinkWord drink]
    GiveOrigin country -> [NamedItem (countryText country)]
    GiveResidence city -> [NamedItem (cityText city)]
    SpeakLanguage language -> [NamedItem (spokenLanguageText language <> "-language")]
    GiveRole role -> [NamedItem (case role of Student -> "university-student"; Teacher -> "teacher")]
    EnjoyActivity activity -> [NamedItem (activityText activity)]
    AskLocation place -> [placeWord place]
    GiveLocation place location -> placeWord place : case location of Here -> []; Near other -> [placeWord other]
    GiveDestination place -> [placeWord place]
    TravelBy transport -> [NamedItem (transportText transport)]
    IdentifyItem _ item -> [shopWord item]
    AskPrice _ item -> [shopWord item]
    GivePrice _ item _ -> [shopWord item]
    RequestQuantity _ item -> [shopWord item]
    GiveMeetingDay day -> [NamedItem (weekdayText day)]
    GiveMeetingPlace place -> [placeWord place]
    RequestRoom{} -> []; RequestHelp -> []
    AskMeetingDay -> []; AskMeetingTime -> []; GiveMeetingTime{} -> []; AskMeetingPlace -> []
    AskClock -> []; TellClock{} -> []; RequestBill -> []
    AskName -> []; GiveName{} -> []; AskToRepeat -> []; AskToSlowDown -> []
    AskOrigin -> []; AskResidence -> []; AskLanguages -> []; AskRole -> []; AskInterests -> []; AskTransport -> []
  where
    drinkWord = NamedItem . drinkText
    placeWord place = NamedItem (case place of Station -> "railway-station"; Hotel -> "hotel"; Toilet -> "toilets")
    shopWord Apple = lexical "apple_N"
    shopWord TravelTicket = NamedItem "travel-ticket"

roomForm :: Text -> Quantity -> Text
roomForm projection nights = projection <> " " <> constructor (quantityText nights)

weekdayText :: Weekday -> Text
weekdayText Monday = "monday"
weekdayText Tuesday = "tuesday"
weekdayForm :: Text -> Weekday -> Text
weekdayForm projection day = projection <> " " <> constructor (weekdayText day)
otherWeekday :: Weekday -> Weekday
otherWeekday Monday = Tuesday
otherWeekday Tuesday = Monday

clockText :: ClockTime -> Text
clockText MorningNine = "09:00"
clockText AfternoonThree = "15:00"
clockForm :: Text -> ClockTime -> Text
clockForm projection time = projection <> " " <> case time of
    MorningNine -> "MorningNine"
    AfternoonThree -> "AfternoonThree"
otherClock :: ClockTime -> ClockTime
otherClock MorningNine = AfternoonThree
otherClock AfternoonThree = MorningNine

pointingText :: Pointing -> Text
pointingText CloseBy = "close-by"
pointingText OverThere = "over-there"
pointingTree :: Pointing -> Text
pointingTree CloseBy = "CloseBy"
pointingTree OverThere = "OverThere"
shopItemTree :: ShopItem -> Text
shopItemTree Apple = "Apple"
shopItemTree TravelTicket = "TravelTicket"
identificationForm :: Text -> Pointing -> ShopItem -> Text
identificationForm projection pointing item = projection <> " " <> pointingTree pointing <> " " <> shopItemTree item
itemName :: ShopItem -> Text
itemName item = "ItemName " <> shopItemTree item

euroText :: EuroAmount -> Text
euroText OneEuro = "one-euro"
euroText TwoEuros = "two-euros"
euroText FiveEuros = "five-euros"
euroText TenEuros = "ten-euros"
euroTree :: EuroAmount -> Text
euroTree OneEuro = "OneEuro"
euroTree TwoEuros = "TwoEuros"
euroTree FiveEuros = "FiveEuros"
euroTree TenEuros = "TenEuros"
priceForm :: Text -> Quantity -> ShopItem -> EuroAmount -> Text
priceForm projection count item amount = quantityForm projection count item <> " " <> euroTree amount
otherAmounts :: EuroAmount -> [EuroAmount]
otherAmounts amount = filter (/= amount) [OneEuro,TwoEuros,FiveEuros,TenEuros]
quantityText :: Quantity -> Text
quantityText One = "one"
quantityText Two = "two"
quantityText Three = "three"
shopItemText :: ShopItem -> Text
shopItemText Apple = "apple"
shopItemText TravelTicket = "travel-ticket"
quantityForm :: Text -> Quantity -> ShopItem -> Text
quantityForm projection count item = projection <> " " <> constructor (quantityText count)
    <> " " <> shopItemTree item

transportText :: Transport -> Text
transportText Bus = "bus"
transportText Train = "train"
otherTransport :: Transport -> Transport
otherTransport Bus = Train
otherTransport Train = Bus
transportForm :: Text -> Transport -> Text
transportForm projection mode = projection <> " " <> constructor (transportText mode)

placeText :: Place -> Text
placeText Station = "station"
placeText Hotel = "hotel"
placeText Toilet = "toilet"
locationText :: Location -> Text
locationText Here = "here"
locationText (Near place) = "near-" <> placeText place
locationTree :: Location -> Text
locationTree Here = "Here"
locationTree (Near place) = "(Near " <> constructor (placeText place) <> ")"
placeForm :: Text -> Place -> Text
placeForm projection place = projection <> " " <> constructor (placeText place)
locationForm :: Text -> Place -> Location -> Text
locationForm projection place location = placeForm projection place <> " " <> locationTree location
otherPlaces :: Place -> [Place]
otherPlaces place = filter (/= place) [Station,Hotel,Toilet]

roleText :: PersonalRole -> Text
roleText Student = "student"
roleText Teacher = "teacher"
otherRole :: PersonalRole -> PersonalRole
otherRole Student = Teacher
otherRole Teacher = Student
roleForm :: Text -> PersonalRole -> Text
roleForm projection role = projection <> " " <> constructor (roleText role)
activityText :: LeisureActivity -> Text
activityText Reading = "reading"
activityText Walking = "walking"
otherActivity :: LeisureActivity -> LeisureActivity
otherActivity Reading = Walking
otherActivity Walking = Reading
activityForm :: Text -> LeisureActivity -> Text
activityForm projection activity = projection <> " " <> constructor (activityText activity)

spokenLanguageText :: SpokenLanguage -> Text
spokenLanguageText FinnishLanguage = "finnish"
spokenLanguageText GermanLanguage = "german"
spokenLanguageText EnglishLanguage = "english"
languageForm :: Text -> SpokenLanguage -> Text
languageForm projection language = projection <> " " <> constructor (spokenLanguageText language) <> "Language"
otherLanguages :: SpokenLanguage -> [SpokenLanguage]
otherLanguages language = filter (/= language) [FinnishLanguage,GermanLanguage,EnglishLanguage]

countryText :: Country -> Text
countryText Finland = "finland"
countryText Germany = "germany"
otherCountry :: Country -> Country
otherCountry Finland = Germany
otherCountry Germany = Finland
countryForm :: Text -> Country -> Text
countryForm projection country = projection <> " " <> constructor (countryText country)
cityText :: City -> Text
cityText Helsinki = "helsinki"
cityText Berlin = "berlin"
otherCity :: City -> City
otherCity Helsinki = Berlin
otherCity Berlin = Helsinki
cityForm :: Text -> City -> Text
cityForm projection city = projection <> " " <> constructor (cityText city)

nameText :: PersonalName -> Text
nameText Lina = "lina"
nameText Omar = "omar"
otherName :: PersonalName -> PersonalName
otherName Lina = Omar
otherName Omar = Lina
nameForm :: Text -> PersonalName -> Text
nameForm projection name = projection <> " " <> constructor (nameText name)

drinkText :: Drink -> Text
drinkText Water = "water"
drinkText Tea = "tea"
drinkText Coffee = "coffee"
containerText :: Container -> Text
containerText Glass = "glass"
containerText Cup = "cup"
servingTree :: Serving -> Text
servingTree (Serving container drink) = constructor (containerText container) <> " " <> constructor (drinkText drink)

everydaySkill, everydayCaseKey :: EverydayCase -> Text
everydaySkill = fst . caseKeys
everydayCaseKey = snd . caseKeys

caseKeys :: EverydayCase -> (Text, Text)
caseKeys selected = case selected of
    RequestRoom nights -> variant "request-room" (quantityText nights <> "-nights")
    RequestHelp -> fixed "request-help"
    AskMeetingDay -> fixed "ask-meeting-day"
    GiveMeetingDay day -> ("give-meeting-day", "meeting-day-" <> weekdayText day)
    AskMeetingTime -> fixed "ask-meeting-time"
    GiveMeetingTime time -> ("give-meeting-time", "meeting-time-" <> clockText time)
    AskMeetingPlace -> fixed "ask-meeting-place"
    GiveMeetingPlace place -> ("give-meeting-place", "meeting-place-" <> placeText place)
    AskClock -> fixed "ask-clock"
    TellClock time -> variant "tell-clock" (clockText time)
    IdentifyItem pointing item -> ("identify-item", "identify-" <> pointingText pointing <> "-" <> shopItemText item)
    AskPrice count item -> variant "ask-price" (quantityText count <> "-" <> shopItemText item)
    GivePrice count item amount -> variant "give-price" (quantityText count <> "-" <> shopItemText item <> "-" <> euroText amount)
    RequestQuantity count item -> ("request-quantity", "request-" <> quantityText count <> "-" <> shopItemText item)
    GiveDestination place -> ("give-destination", "destination-" <> placeText place)
    AskTransport -> fixed "ask-transport"
    TravelBy mode -> variant "travel-by" (transportText mode)
    AskLocation place -> variant "ask-location" (placeText place)
    GiveLocation place location -> ("give-location", "locate-" <> placeText place <> "-" <> locationText location)
    RequestDrink (Serving container drink) -> ("request-drink", containerText container <> "-" <> drinkText drink)
    AskAvailability drink -> ("ask-availability", "ask-" <> drinkText drink)
    ReplyAvailability availability drink -> ("reply-availability", availabilityText availability <> "-" <> drinkText drink)
    ExpressPreference preference drink -> ("drink-preference", preferenceText preference <> "-" <> drinkText drink)
    RequestBill -> ("request-bill", "bill")
    AskName -> fixed "ask-name"
    GiveName name -> variant "give-name" (nameText name)
    AskToRepeat -> ("request-repetition", "repeat")
    AskToSlowDown -> ("request-slower-speech", "slower")
    AskRole -> fixed "ask-role"
    GiveRole role -> variant "give-role" (roleText role)
    AskInterests -> fixed "ask-interests"
    EnjoyActivity activity -> ("enjoy-activity", "enjoy-" <> activityText activity)
    AskLanguages -> fixed "ask-languages"
    SpeakLanguage language -> ("speak-language", "speak-" <> spokenLanguageText language)
    AskOrigin -> fixed "ask-origin"
    GiveOrigin country -> variant "give-origin" (countryText country)
    AskResidence -> fixed "ask-residence"
    GiveResidence city -> variant "give-residence" (cityText city)
  where
    fixed key = (key, key)
    variant skill suffix = (skill, skill <> "-" <> suffix)

preferenceText :: DrinkPreference -> Text
preferenceText Likes = "likes"
preferenceText DoesNotLike = "does-not-like"
oppositePreference :: DrinkPreference -> DrinkPreference
oppositePreference Likes = DoesNotLike
oppositePreference DoesNotLike = Likes

availabilityText :: Availability -> Text
availabilityText Available = "available"
availabilityText Unavailable = "unavailable"
opposite :: Availability -> Availability
opposite Available = Unavailable
opposite Unavailable = Available

contrasts :: Serving -> [Serving]
contrasts (Serving container drink) = [Serving container other | other <- otherDrinks drink]
    <> [Serving other drink | other <- [Glass,Cup], other /= container]
data Punctuation = Plain | Question | FinnishQuestion
data CueSource = ModelCue | SpokenLabel Text | ProseLabel Text deriving stock (Eq)
data EverydayForms = EverydayForms
    { answerNormalization :: Language -> Normalization
    , modelPunctuation :: Punctuation, modelForm :: Text, cueSource :: CueSource
    , contextQuestions :: [Text], answerForms :: [(Text,Classification)]
    }

caseForms :: EverydayCase -> EverydayForms
caseForms (RequestRoom nights) = EverydayForms numericNormalization FinnishQuestion (roomForm "RoomModel" nights) ModelCue []
    ((roomForm "RoomAnswers" nights,Achieved) :
        [(roomForm "RoomAnswers" other,Conflicting) | other <- [One,Two,Three], other /= nights])
caseForms RequestHelp = EverydayForms phraseNormalization Question "HelpModel" ModelCue []
    [("HelpAnswers",Achieved),("HelpOffer",Conflicting)]
caseForms AskMeetingDay = EverydayForms phraseNormalization Question "MeetingDayQuestion" ModelCue []
    [("MeetingDayQuestion",Achieved),("MeetingTimeQuestion",Conflicting),("MeetingPlaceQuestion",Conflicting)
    ,("MeetingDayAnswers Monday",Conflicting)]
caseForms (GiveMeetingDay day) = EverydayForms phraseNormalization Plain (weekdayForm "MeetingDayModel" day)
    (SpokenLabel (weekdayForm "WeekdayLabel" day)) ["MeetingDayQuestion"]
    ([(weekdayForm "MeetingDayAnswers" day,Achieved),(weekdayForm "MeetingDayShort" day,AppropriateAlternative)
    ,(weekdayForm "MeetingDayNegative" day,Conflicting),(weekdayForm "MeetingDayAnswers" (otherWeekday day),Conflicting)
    ,(weekdayForm "MeetingDayShort" (otherWeekday day),Conflicting),("MeetingDayQuestion",Conflicting)]
    <> meetingFieldConflicts MeetingDay)
caseForms AskMeetingTime = EverydayForms phraseNormalization Question "MeetingTimeQuestion" ModelCue []
    [("MeetingTimeQuestion",Achieved),("MeetingDayQuestion",Conflicting),("MeetingPlaceQuestion",Conflicting)
    ,("ClockQuestionAnswers",Conflicting),("MeetingTimeAnswers MorningNine",Conflicting)]
caseForms (GiveMeetingTime time) = EverydayForms numericNormalization Plain (clockForm "MeetingTimeModel" time)
    (ProseLabel (clockForm "ClockLabel" time)) ["MeetingTimeQuestion"]
    ([(clockForm "MeetingTimeAnswers" time,Achieved),(clockForm "MeetingTimeShort" time,AppropriateAlternative)
    ,(clockForm "MeetingTimeNegative" time,Conflicting),(clockForm "MeetingTimeAnswers" (otherClock time),Conflicting)
    ,(clockForm "ClockLabel" time,AppropriateAlternative),(clockForm "ClockLabel" (otherClock time),Conflicting)
    ,(clockForm "MeetingTimeShort" (otherClock time),Conflicting),(clockForm "ClockAnswers" time,Conflicting)
    ,("MeetingTimeQuestion",Conflicting)] <> meetingFieldConflicts MeetingTime)
caseForms AskMeetingPlace = EverydayForms phraseNormalization Question "MeetingPlaceQuestion" ModelCue []
    [("MeetingPlaceQuestion",Achieved),("MeetingDayQuestion",Conflicting),("MeetingTimeQuestion",Conflicting)
    ,("MeetingPlaceAnswers Station",Conflicting)]
caseForms (GiveMeetingPlace place) = EverydayForms phraseNormalization Plain (placeForm "MeetingPlaceModel" place)
    (SpokenLabel (placeForm "PlaceLabel" place)) ["MeetingPlaceQuestion"]
    ([(placeForm "MeetingPlaceAnswers" place,Achieved),(placeForm "MeetingPlaceShort" place,AppropriateAlternative)
    ,(placeForm "MeetingPlaceNegative" place,Conflicting),("MeetingPlaceQuestion",Conflicting)]
    <> [(placeForm projection other,Conflicting) | other <- otherPlaces place, projection <- ["MeetingPlaceAnswers","MeetingPlaceShort"]]
    <> meetingFieldConflicts MeetingPlace)
caseForms AskClock = EverydayForms phraseNormalization Question "ClockQuestion" ModelCue []
    [("ClockQuestionAnswers",Achieved),("ClockAnswers MorningNine",Conflicting),("ClockAnswers AfternoonThree",Conflicting)]
caseForms (TellClock time) = EverydayForms numericNormalization Plain (clockForm "ClockModel" time)
    (ProseLabel (clockForm "ClockLabel" time)) ["ClockQuestion"]
    [(clockForm "ClockAnswers" time,Achieved),(clockForm "ClockShort" time,AppropriateAlternative)
    ,(clockForm "ClockAnswers" (otherClock time),Conflicting),(clockForm "ClockShort" (otherClock time),Conflicting)
    ,("ClockQuestionAnswers",Conflicting)]
caseForms (IdentifyItem pointing item) = EverydayForms phraseNormalization Plain (identificationForm "IdentificationModel" pointing item)
    (SpokenLabel (itemName item)) []
    ([(identificationForm "IdentificationAnswers" pointing item,Achieved)]
        <> [("IdentificationShort " <> shopItemTree item,AppropriateAlternative)]
        <> [(identificationForm "IdentificationNegative" position item,Conflicting) | position <- [CloseBy,OverThere]]
        <> [(identificationForm "IdentificationAnswers" position other,Conflicting)
            | position <- [CloseBy,OverThere], other <- [Apple,TravelTicket], other /= item]
        <> [("IdentificationShort " <> shopItemTree other,Conflicting) | other <- [Apple,TravelTicket], other /= item])
caseForms (AskPrice count item) = EverydayForms numericNormalization Question (quantityForm "PriceQuestion" count item) ModelCue []
    ((quantityForm "PriceQuestionAnswers" count item,Achieved) :
        [(quantityForm "PriceQuestionAnswers" other item,Conflicting) | other <- [One,Two,Three], other /= count]
        <> [(quantityForm "PriceQuestionAnswers" count other,Conflicting) | other <- [Apple,TravelTicket], other /= item]
        <> [(quantityForm "QuantityAnswers" count item,Conflicting)])
caseForms (GivePrice count item amount) = EverydayForms numericNormalization Plain (priceForm "PriceModel" count item amount) ModelCue [quantityForm "PriceQuestion" count item]
    ([(priceForm "PriceAnswers" count item amount,Achieved),("PriceShort " <> euroTree amount,AppropriateAlternative)]
        <> [(priceForm "PriceAnswers" count item other,Conflicting) | other <- otherAmounts amount]
        <> [("PriceShort " <> euroTree other,Conflicting) | other <- otherAmounts amount]
        <> [(priceForm "PriceAnswers" other item amount,Conflicting) | other <- [One,Two,Three], other /= count]
        <> [(priceForm "PriceAnswers" count other amount,Conflicting) | other <- [Apple,TravelTicket], other /= item]
        <> [(quantityForm "PriceQuestionAnswers" count item,Conflicting)])
caseForms (RequestQuantity count item) = EverydayForms numericNormalization FinnishQuestion (quantityForm "QuantityRequest" count item)
    (SpokenLabel (quantityForm "QuantityName" count item)) []
    ((quantityForm "QuantityAnswers" count item,Achieved) :
        [(quantityForm "QuantityAnswers" other item,Conflicting) | other <- [One,Two,Three],other /= count]
        <> [(quantityForm "QuantityAnswers" count other,Conflicting) | other <- [Apple,TravelTicket],other /= item])
caseForms (GiveDestination place) = EverydayForms phraseNormalization Plain (placeForm "DestinationModel" place) ModelCue []
    ([(placeForm "DestinationAnswers" place,Achieved),(placeForm "DestinationShort" place,AppropriateAlternative)
     ,(placeForm "DestinationNegative" place,Conflicting),(placeForm "SpeakerAtPlace" place,Conflicting)
     ,(placeForm "LocationQuestion" place,Conflicting)]
    <> [(placeForm projection other,Conflicting) | other <- otherPlaces place, projection <- ["DestinationAnswers","DestinationShort"]])
caseForms AskTransport = EverydayForms phraseNormalization Question "TransportQuestion" ModelCue []
    [("TransportQuestionAnswers",Achieved),("TransportModel Bus",Conflicting)
    ,("LocationQuestion Station",Conflicting),("DestinationModel Station",Conflicting)]
caseForms (TravelBy mode) = EverydayForms phraseNormalization Plain (transportForm "TransportModel" mode) ModelCue ["TransportQuestion"]
    ([(transportForm "TransportAnswers" mode,Achieved),(transportForm "TransportShort" mode,AppropriateAlternative)
     ,(transportForm "TransportNegative" mode,Conflicting),("TransportQuestionAnswers",Conflicting)
     ,("DestinationAnswers Station",Conflicting)]
    <> [(transportForm projection (otherTransport mode),Conflicting) | projection <- ["TransportAnswers","TransportShort"]])
caseForms (AskLocation place) = EverydayForms phraseNormalization Question model ModelCue []
    ((model,Achieved) : [(placeForm "LocationQuestion" other,Conflicting) | other <- otherPlaces place]
    <> [(locationForm "LocationModel" place Here,Conflicting)])
  where model = placeForm "LocationQuestion" place
caseForms (GiveLocation place location) = EverydayForms phraseNormalization Plain (locationForm "LocationModel" place location) ModelCue [placeForm "LocationQuestion" place]
    ([(locationForm "LocationAnswers" place location,Achieved)
     ,("LocationShort " <> locationTree location,AppropriateAlternative)
     ,(locationForm "LocationNegative" place location,Conflicting)
     ,(placeForm "LocationQuestion" place,Conflicting)]
    <> [(locationForm "LocationAnswers" place other,Conflicting)
        | other <- [Here,Near Station,Near Hotel,Near Toilet], other /= location, other /= Near place]
    -- Use the full sentence with the other place as subject: in Mandarin a
    -- reply without a subject still refers to the place asked about.
    <> [(locationForm "LocationModel" other location,Conflicting)
        | other <- otherPlaces place, location /= Near other])
caseForms (RequestDrink serving) = EverydayForms phraseNormalization FinnishQuestion (servingForm "Request" serving)
    (SpokenLabel (servingForm "ServingName" serving)) []
    (forms serving Achieved <> concatMap (`forms` Conflicting) (contrasts serving))
  where
    forms selected classification = [(servingForm projection selected,classification) | projection <- ["Request","BriefRequest"]]
caseForms (AskAvailability drink) = EverydayForms phraseNormalization Question (availabilityQuestion drink) ModelCue []
    ((availabilityQuestion drink,Achieved) : [(availabilityQuestion other,Conflicting) | other <- otherDrinks drink]
        <> [(availabilityReply availability drink,Conflicting) | availability <- [Available,Unavailable]])
caseForms (ReplyAvailability availability drink) = EverydayForms phraseNormalization Plain model ModelCue [availabilityQuestion drink]
    ([(model,Achieved),(availabilityShort availability,Achieved)]
        <> [(availabilityReply (opposite availability) drink,Conflicting),(availabilityShort (opposite availability),Conflicting)]
        <> [(availabilityReply availability other,Conflicting) | other <- otherDrinks drink]
        <> [(availabilityQuestion drink,Conflicting)])
  where model = availabilityReply availability drink
caseForms (ExpressPreference preference drink) = EverydayForms phraseNormalization Plain (preferenceForm "PreferenceModel" preference drink) ModelCue []
    ([(preferenceForm "PreferenceAnswers" preference drink,Achieved)
     ,(preferenceForm "PreferenceAnswers" (oppositePreference preference) drink,Conflicting)]
     <> [(preferenceForm "PreferenceAnswers" preference other,Conflicting) | other <- otherDrinks drink]
     <> [(availabilityReply Available drink,Conflicting),(servingForm "Request" (Serving Cup drink),Conflicting)])
caseForms RequestBill = EverydayForms phraseNormalization FinnishQuestion "RequestBill" ModelCue []
    [("RequestBill",Achieved),("BriefBill",Achieved)
    ,(servingForm "Request" (Serving Cup Coffee),Conflicting),(availabilityQuestion Coffee,Conflicting)]
caseForms AskName = EverydayForms phraseNormalization Question "NameQuestion" ModelCue []
    [("NameQuestionAnswers",Achieved),("NameReply Lina",Conflicting),("RepairModel RepeatSpeech",Conflicting)]
caseForms (GiveName name) = EverydayForms phraseNormalization Plain (nameForm "NameReply" name) ModelCue ["NameQuestion"]
    ([(nameForm "NameReplyAnswers" name,Achieved),(nameForm "NameLabel" name,AppropriateAlternative)]
    <> [(nameForm projection (otherName name),Conflicting) | projection <- ["NameReplyAnswers","NameLabel"]]
    <> [("NameQuestionAnswers",Conflicting)])
caseForms AskToRepeat = repairForms "RepeatSpeech" "SlowerSpeech"
caseForms AskToSlowDown = repairForms "SlowerSpeech" "RepeatSpeech"
caseForms AskRole = EverydayForms phraseNormalization Question "RoleQuestion" ModelCue []
    [("RoleQuestionAnswers",Achieved),("InterestQuestionAnswers",Conflicting),("RoleModel Student",Conflicting)]
caseForms (GiveRole role) = EverydayForms phraseNormalization Plain (roleForm "RoleModel" role) ModelCue ["RoleQuestion"]
    ([(roleForm "RoleAnswers" role,Achieved),(roleForm "RoleShort" role,AppropriateAlternative)
     ,(roleForm "RoleNegative" role,Conflicting)]
    <> [(roleForm projection (otherRole role),Conflicting) | projection <- ["RoleAnswers","RoleShort"]])
caseForms AskInterests = EverydayForms phraseNormalization Question "InterestQuestion" ModelCue []
    [("InterestQuestionAnswers",Achieved),("RoleQuestionAnswers",Conflicting),("InterestModel Reading",Conflicting)]
caseForms (EnjoyActivity activity) = EverydayForms phraseNormalization Plain (activityForm "InterestModel" activity) ModelCue ["InterestQuestion"]
    ([(activityForm "InterestAnswers" activity,Achieved),(activityForm "InterestShort" activity,AppropriateAlternative)
     ,(activityForm "InterestNegative" activity,Conflicting)]
    <> [(activityForm projection (otherActivity activity),Conflicting) | projection <- ["InterestAnswers","InterestShort"]])
caseForms AskLanguages = EverydayForms phraseNormalization Question "LanguagesQuestion" ModelCue []
    [("LanguagesQuestionAnswers",Achieved),("OriginQuestionAnswers",Conflicting),("LanguageModel FinnishLanguage",Conflicting)]
caseForms (SpeakLanguage language) = EverydayForms phraseNormalization Plain (languageForm "LanguageModel" language) ModelCue ["LanguagesQuestion"]
    ([(languageForm "LanguageAnswers" language,Achieved),(languageForm "LanguageShort" language,AppropriateAlternative)
     ,(languageForm "LanguageNegative" language,Conflicting)]
    <> [(languageForm projection other,Conflicting) | other <- otherLanguages language, projection <- ["LanguageAnswers","LanguageShort"]])
caseForms AskOrigin = EverydayForms phraseNormalization Question "OriginQuestion" ModelCue []
    [("OriginQuestionAnswers",Achieved),("ResidenceQuestionAnswers",Conflicting),("OriginAnswers Finland",Conflicting)]
caseForms (GiveOrigin country) = EverydayForms phraseNormalization Plain (countryForm "OriginModel" country) ModelCue ["OriginQuestion"]
    [(countryForm "OriginAnswers" country,Achieved),(countryForm "OriginShort" country,AppropriateAlternative)
    ,(countryForm "OriginAnswers" (otherCountry country),Conflicting),(countryForm "OriginShort" (otherCountry country),Conflicting)
    ,(countryForm "CountryResidence" country,Conflicting)]
caseForms AskResidence = EverydayForms phraseNormalization Question "ResidenceQuestion" ModelCue []
    [("ResidenceQuestionAnswers",Achieved),("OriginQuestionAnswers",Conflicting),("ResidenceAnswers Helsinki",Conflicting)]
caseForms (GiveResidence city) = EverydayForms phraseNormalization Plain (cityForm "ResidenceModel" city) ModelCue ["ResidenceQuestion"]
    [(cityForm "ResidenceAnswers" city,Achieved),(cityForm "ResidenceShort" city,AppropriateAlternative)
    ,(cityForm "ResidenceAnswers" (otherCity city),Conflicting),(cityForm "ResidenceShort" (otherCity city),Conflicting)
    ,(cityForm "CityOrigin" city,Conflicting)]

meetingFieldConflicts :: MeetingField -> [(Text,Classification)]
meetingFieldConflicts requested =
    [(tree,Conflicting) | (field,trees) <- fields, field /= requested, tree <- trees]
  where
    fields = [(MeetingDay,[weekdayForm "MeetingDayAnswers" day | day <- [Monday,Tuesday]])
        ,(MeetingTime,[clockForm "MeetingTimeAnswers" time | time <- [MorningNine,AfternoonThree]])
        ,(MeetingPlace,[placeForm "MeetingPlaceAnswers" place | place <- [Station,Hotel]])]

repairForms :: Text -> Text -> EverydayForms
repairForms intended other = EverydayForms phraseNormalization FinnishQuestion ("RepairModel " <> intended) ModelCue []
    [("RepairAnswers " <> intended,Achieved),("RepairAnswers " <> other,Conflicting)
    ,("NameQuestionAnswers",Conflicting)]

preferenceForm :: Text -> DrinkPreference -> Drink -> Text
preferenceForm projection preference drink = projection <> " (" <> intent <> " " <> constructor (drinkText drink) <> ")"
  where intent = case preference of Likes -> "Like"; DoesNotLike -> "DoNotLike"

servingForm :: Text -> Serving -> Text
servingForm projection serving = projection <> " (" <> servingTree serving <> ")"
availabilityQuestion :: Drink -> Text
availabilityQuestion drink = "AvailabilityQuestion " <> constructor (drinkText drink)
availabilityReply :: Availability -> Drink -> Text
availabilityReply availability drink = constructor (availabilityText availability) <> "Reply " <> constructor (drinkText drink)
availabilityShort :: Availability -> Text
availabilityShort availability = constructor (availabilityText availability) <> "Short"
constructor :: Text -> Text
constructor text = T.toUpper (T.take 1 text) <> T.drop 1 text
otherDrinks :: Drink -> [Drink]
otherDrinks drink = filter (/= drink) [Water,Tea,Coffee]
request :: Presentation -> Text -> GrammarRequest
request = GrammarRequest EverydayGrammar

resolveCue :: EverydayForms -> (Text, Maybe Punctuation)
resolveCue forms = case cueSource forms of
    ModelCue -> (modelForm forms, Just (modelPunctuation forms))
    SpokenLabel label -> (label, Just Plain)
    ProseLabel label -> (label, Nothing)

everydayRequests :: Language -> [Language] -> EverydayCase -> Set GrammarRequest
everydayRequests target cues selected = Set.fromList $
    [request (Natural cue) cueExpression | cue <- cues]
    <> map (request (Natural target)) (targetUtterances <> map fst (answerForms forms))
    <> [request MandarinPinyin cueExpression | Mandarin `elem` cues, isJust cuePunctuation]
    <> [request MandarinPinyin expression | target == Mandarin, expression <- targetUtterances]
  where
    forms = caseForms selected
    (cueExpression, cuePunctuation) = resolveCue forms
    targetUtterances = modelForm forms : contextQuestions forms
