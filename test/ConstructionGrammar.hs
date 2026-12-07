module ConstructionGrammar (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Palaver.Content.Load (LoadedContent (..))
import TestSupport (right)
import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language (..))
import Palaver.GF.Grammar
import Palaver.GF.Resources (GrammarId (..), Registry, registryGrammar)
import Palaver.GF.Types (GFRecognition (..))

-- The expected sentences were written for these tests, not checked by native
-- speakers.
tests :: IO LoadedContent -> TestTree
tests published = testGroup "construction grammars"
    [ testCase "response constructions" (published >>= checkReplies . loadedRegistry)
    , testCase "address and number" (published >>= checkAddress . loadedRegistry)
    , testCase "everyday utterances and recombinations" (published >>= checkEveryday . loadedRegistry)
    ]


checkReplies :: Registry -> IO ()
checkReplies registry = do
    response <- right (registryGrammar registry ResponseGrammar)
    zh <- right (profile response "PalaverResponseCmnHans" (Natural Mandarin))
    py <- right (profile response "PalaverResponseCmnPinyin" MandarinPinyin)
    en <- right (profile response "PalaverResponseEng" (Natural English))
    de <- right (profile response "PalaverResponseGer" (Natural German))
    sv <- right (profile response "PalaverResponseSwe" (Natural Swedish))
    forM_ [("Possession book_N","你有书吗","有","我有书","我没有书")
          ,("Membership student_N","你是学生吗","是","我是学生","我不是学生")
          ,("Property tired_A","你累吗","很累","我很累","我不累")
          ,("Possession apple_N","你有苹果吗","有","我有苹果","我没有苹果")
          ,("Property cold_A","你冷吗","很冷","我很冷","我不冷")] $ \(c,q,s,f,n) ->
        forM_ [("Ask",q),("ShortPositive",s),("FullPositive",f),("FullNegative",n)] $ \(projection,expected) ->
            (if projection == "ShortPositive" then surface else witness) response zh (projection <> " (" <> c <> ")") expected
    forM_ [("Possession book_N","nǐ yǒu shū ma","yǒu","wǒ yǒu shū","wǒ méi yǒu shū")
          ,("Possession apple_N","nǐ yǒu píngguǒ ma","yǒu","wǒ yǒu píngguǒ","wǒ méi yǒu píngguǒ")
          ,("Membership student_N","nǐ shì xuéshēng ma","shì","wǒ shì xuéshēng","wǒ bú shì xuéshēng")
          ,("Property tired_A","nǐ lèi ma","hěn lèi","wǒ hěn lèi","wǒ bú lèi")
          ,("Property cold_A","nǐ lěng ma","hěn lěng","wǒ hěn lěng","wǒ bù lěng")] $ \(c,q,s,f,n) ->
        forM_ [("Ask",q),("ShortPositive",s),("FullPositive",f),("FullNegative",n)] $ \(projection,expected) ->
            (if projection == "ShortPositive" then surface else witness) response py (projection <> " (" <> c <> ")") expected
    witness response en "Ask (Possession book_N)" "do you have a book"
    witness response de "Ask (Possession book_N)" "hast du ein Buch"
    witness response sv "Ask (Possession book_N)" "har du en bok"
    surface response en "ShortPositive (Possession book_N)" "yes"
    surface response de "ShortPositive (Possession book_N)" "ja"
    forM_ [("Eng",English,"do you have a book","yes","no")
          ,("Ger",German,"hast du ein Buch","ja","nein")
          ,("Swe",Swedish,"har du en bok","ja","nej")
          ,("Fre",French,"tu as un livre","oui","non")
          ,("Cze",Czech,"máš ty knihu","ano","ne")
          ,("Fin",Finnish,"onko sinulla kirja","on","ei ole")
          ,("CmnHans",Mandarin,"你有书吗","有","没有")] $ \(suffix,language,question,positive,negative) -> do
        presentation <- right (profile response ("PalaverResponse" <> suffix) (Natural language))
        forM_ [("Ask",question),("ShortPositive",positive),("ShortNegative",negative)] $ \(projection,expected) ->
            surface response presentation (projection <> " (Possession book_N)") expected
    fi <- right (profile response "PalaverResponseFin" (Natural Finnish))
    forM_ [("Possession apple_N","on","ei ole"),("Membership student_N","olen","en ole"),("Property tired_A","olen","en ole")] $ \(selected,positive,negative) ->
        forM_ [("ShortPositive",positive),("ShortNegative",negative)] $ \(projection,expected) -> surface response fi (projection <> " (" <> selected <> ")") expected
    fre <- right (profile response "PalaverResponseFre" (Natural French))
    surface response fre "FullPositive (Possession book_N)" "j'ai un livre"
    surface response fre "FullNegative (Possession book_N)" "je n'ai aucun livre"
    witness response de "FullNegative (Possession book_N)" "ich habe kein Buch"
    surface response py "ShortNegative (Possession book_N)" "méi yǒu"
    surface response zh "ShortNegative (Membership student_N)" "不是"
    surface response zh "ShortNegative (Property cold_A)" "不冷"

checkAddress :: Registry -> IO ()
checkAddress registry = do
    address <- right (registryGrammar registry AddressGrammar)
    fr <- right (profile address "PalaverAddressFre" (Natural French))
    ger <- right (profile address "PalaverAddressGer" (Natural German))
    eng <- right (profile address "PalaverAddressEng" (Natural English))
    surface address fr "AddressQuestion (Address OnePerson Respectful come_V)" "vous venez ?"
    surface address fr "AddressQuestion (Address OnePerson Familiar work_V)" "tu travailles ?"
    surface address fr "AddressQuestion (Address OnePerson Respectful work_V)" "vous travaillez ?"
    surface address fr "AddressQuestion (Address SeveralPeople Familiar come_V)" "vous venez ?"
    surface address ger "AddressQuestion (Address OnePerson Respectful come_V)" "kommen Sie ?"
    surface address ger "AddressQuestion (Address SeveralPeople Familiar come_V)" "kommt ihr ?"
    surface address eng "AddressQuestion (Address OnePerson Respectful come_V)" "are you coming ?"
    surface address eng "AddressQuestion (Address OnePerson Familiar come_V)" "are you coming ?"

checkEveryday :: Registry -> IO ()
checkEveryday registry = do
    everyday <- right (registryGrammar registry EverydayGrammar)
    forM_ [("Eng",English,"one room for one night please","one room for two nights please","one room for three nights please","can you help me")
          ,("Swe",Swedish,"ett rum för en natt tack","ett rum för två nätter tack","ett rum för tre nätter tack","kan du hjälpa mig")
          ,("Ger",German,"ein Zimmer für eine Nacht bitte","ein Zimmer für zwei Nächte bitte","ein Zimmer für drei Nächte bitte","können Sie mir helfen")
          ,("Fin",Finnish,"saisinko yhden huoneen yhdeksi yöksi","saisinko yhden huoneen kahdeksi yöksi","saisinko yhden huoneen kolmeksi yöksi","voisitko auttaa minua")
          ,("Cze",Czech,"jeden pokoj na jednu noc prosím","jeden pokoj na dvě noci prosím","jeden pokoj na tři noci prosím","můžete mi pomoci")
          ,("Fre",French,"une chambre pour une nuit s'il vous plaît","une chambre pour deux nuits s'il vous plaît","une chambre pour trois nuits s'il vous plaît","pouvez-vous m'aider")
          ,("CmnHans",Mandarin,"我想要一间房间，住一晚","我想要一间房间，住两晚","我想要一间房间，住三晚","你能帮我吗")] $ \(suffix,language,one,two,three,help) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ [("RoomModel One",one),("RoomModel Two",two),("RoomModel Three",three),("HelpModel",help)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            let tokens = case language of
                    French -> T.replace "m'aider" "m' &+ aider" (T.replace "-" " &+ - &+ " expected)
                    Finnish -> finnishRequestTokens expected
                    _ -> expected
            parseWitness everyday presentation tree tokens
    practicalFrench <- right (profile everyday "PalaverEverydayFre" (Natural French))
    surface everyday practicalFrench "HelpOffer" "puis-je t'aider"
    parseWitness everyday practicalFrench "HelpOffer" "puis &+ - &+ je t' &+ aider"
    forM_ [("Eng",English,
            [("MeetingDayQuestion","on which day are we meeting"),
             ("MeetingTimeQuestion","at what time are we meeting"),
             ("MeetingPlaceQuestion","where are we meeting"),
             ("MeetingDayModel Monday","we are meeting on Monday"),
             ("MeetingDayModel Tuesday","we are meeting on Tuesday"),
             ("MeetingTimeModel MorningNine","we are meeting at nine o’clock"),
             ("MeetingTimeModel AfternoonThree","we are meeting at three o’clock"),
             ("MeetingPlaceModel Station","we are meeting at the railway station"),
             ("MeetingPlaceModel Hotel","we are meeting at the hotel")])
          ,("Swe",Swedish,
            [("MeetingDayQuestion","vilken dag ses vi"),
             ("MeetingTimeQuestion","vilken tid ses vi"),
             ("MeetingPlaceQuestion","var ses vi"),
             ("MeetingDayModel Monday","vi ses på måndag"),
             ("MeetingDayModel Tuesday","vi ses på tisdag"),
             ("MeetingTimeModel MorningNine","vi ses klockan nio"),
             ("MeetingTimeModel AfternoonThree","vi ses klockan tre"),
             ("MeetingPlaceModel Station","vi ses på järnvägsstationen"),
             ("MeetingPlaceModel Hotel","vi ses på hotellet")])
          ,("Ger",German,
            [("MeetingDayQuestion","an welchem Tag treffen wir uns"),
             ("MeetingTimeQuestion","um welche Uhrzeit treffen wir uns"),
             ("MeetingPlaceQuestion","wo treffen wir uns"),
             ("MeetingDayModel Monday","wir treffen uns am Montag"),
             ("MeetingDayModel Tuesday","wir treffen uns am Dienstag"),
             ("MeetingTimeModel MorningNine","wir treffen uns um neun Uhr"),
             ("MeetingTimeModel AfternoonThree","wir treffen uns um fünfzehn Uhr"),
             ("MeetingPlaceModel Station","wir treffen uns am Bahnhof"),
             ("MeetingPlaceModel Hotel","wir treffen uns im Hotel")])
          ,("Fin",Finnish,
            [("MeetingDayQuestion","minä päivänä tapaamme"),
             ("MeetingTimeQuestion","mihin aikaan tapaamme"),
             ("MeetingPlaceQuestion","missä tapaamme"),
             ("MeetingDayModel Monday","tapaamme maanantaina"),
             ("MeetingDayModel Tuesday","tapaamme tiistaina"),
             ("MeetingTimeModel MorningNine","tapaamme kello yhdeksän"),
             ("MeetingTimeModel AfternoonThree","tapaamme kello viisitoista"),
             ("MeetingPlaceModel Station","tapaamme rautatieasemalla"),
             ("MeetingPlaceModel Hotel","tapaamme hotellissa")])
          ,("Cze",Czech,
            [("MeetingDayQuestion","který den se sejdeme"),
             ("MeetingTimeQuestion","v kolik hodin se sejdeme"),
             ("MeetingPlaceQuestion","kde se sejdeme"),
             ("MeetingDayModel Monday","sejdeme se v pondělí"),
             ("MeetingDayModel Tuesday","sejdeme se v úterý"),
             ("MeetingTimeModel MorningNine","sejdeme se v devět hodin"),
             ("MeetingTimeModel AfternoonThree","sejdeme se v patnáct hodin"),
             ("MeetingPlaceModel Station","sejdeme se na vlakovém nádraží"),
             ("MeetingPlaceModel Hotel","sejdeme se v hotelu")])
          ,("Fre",French,
            [("MeetingDayQuestion","quel jour nous retrouvons-nous"),
             ("MeetingTimeQuestion","à quelle heure nous retrouvons-nous"),
             ("MeetingPlaceQuestion","où nous retrouvons-nous"),
             ("MeetingDayModel Monday","nous nous retrouvons lundi"),
             ("MeetingDayModel Tuesday","nous nous retrouvons mardi"),
             ("MeetingTimeModel MorningNine","nous nous retrouvons à neuf heures"),
             ("MeetingTimeModel AfternoonThree","nous nous retrouvons à quinze heures"),
             ("MeetingPlaceModel Station","nous nous retrouvons à la gare"),
             ("MeetingPlaceModel Hotel","nous nous retrouvons à l'hôtel")])
          ,("CmnHans",Mandarin,
            [("MeetingDayQuestion","我们哪天见面"),
             ("MeetingTimeQuestion","我们几点见面"),
             ("MeetingPlaceQuestion","我们在哪里见面"),
             ("MeetingDayModel Monday","星期一我们见面"),
             ("MeetingDayModel Tuesday","星期二我们见面"),
             ("MeetingTimeModel MorningNine","九点我们见面"),
             ("MeetingTimeModel AfternoonThree","三点我们见面"),
             ("MeetingPlaceModel Station","我们在火车站见面"),
             ("MeetingPlaceModel Hotel","我们在旅馆见面")])] $ \(suffix,language,cases) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ cases $ \(tree,expected) -> do
            surface everyday presentation tree expected
            let tokens = case language of
                    -- GF parser bug: it keeps only the first token of a multi-token
                    -- pre alternative, losing l' and its &+ after à. So parse
                    -- "à hôtel"; the surface check above still requires "à l'hôtel".
                    French -> T.replace "à l'hôtel" "à hôtel" (T.replace "-" " &+ - &+ " expected)
                    Finnish -> T.replace "viisitoista" "viisi &+ toista" expected
                    _ -> expected
            parseWitness everyday presentation tree tokens
    forM_ [("Eng",English,"what time is it","it is nine o’clock","it is three o’clock")
          ,("Swe",Swedish,"vad är klockan","klockan är nio","klockan är tre")
          ,("Ger",German,"wie spät ist es","es ist neun Uhr","es ist fünfzehn Uhr")
          ,("Fin",Finnish,"paljonko kello on","kello on yhdeksän","kello on viisitoista")
          ,("Cze",Czech,"kolik hodin je teď","je devět hodin","je patnáct hodin")
          ,("Fre",French,"quelle heure est-il","il est neuf heures","il est quinze heures")
          ,("CmnHans",Mandarin,"现在是几点","现在是九点","现在是三点")] $ \(suffix,language,question,morning,afternoon) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ [("ClockQuestion",question),("ClockModel MorningNine",morning),("ClockModel AfternoonThree",afternoon)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            let tokens = case language of
                    French -> T.replace "-" " &+ - &+ " expected
                    Finnish -> T.replace "viisitoista" "viisi &+ toista" expected
                    _ -> expected
            parseWitness everyday presentation tree tokens
    -- French uses "c'est" for both near and far.
    forM_ [("Eng",English,"this is an apple","that is a travel ticket","that is an apple")
          ,("Swe",Swedish,"det här är ett äpple","det där är en biljett","det där är ett äpple")
          ,("Ger",German,"das hier ist ein Apfel","das da ist eine Fahrkarte","das da ist ein Apfel")
          ,("Fin",Finnish,"tämä on omena","tuo on matkalippu","tuo on omena")
          ,("Cze",Czech,"toto je jablko","tamto je jízdenka","tamto je jablko")
          ,("Fre",French,"c'est une pomme","c'est un billet","c'est une pomme")
          ,("CmnHans",Mandarin,"这是一个苹果","那是一张车票","那是一个苹果")] $ \(suffix,language,near,far,recombined) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ [("IdentificationModel CloseBy Apple",near),("IdentificationModel OverThere TravelTicket",far)
              ,("IdentificationModel OverThere Apple",recombined)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            -- GF parser bug (see above): parse "c' est" without the &+; the
            -- surface check still requires "c'est".
            parseWitness everyday presentation tree (if language == French then T.replace "c'est" "c' est" expected else expected)
    forM_ [("Eng",English,"how much do two travel tickets cost","one apple costs one euro","three apples cost five euros")
          ,("Swe",Swedish,"hur mycket kostar två biljetter","ett äpple kostar en euro","tre äpplen kostar fem euro")
          ,("Ger",German,"wie viel kosten zwei Fahrkarten","ein Apfel kostet einen Euro","drei Äpfel kosten fünf Euro")
          ,("Fin",Finnish,"kuinka paljon kaksi matkalippua maksaa","yksi omena maksaa yhden euron","kolme omenaa maksaa viisi euroa")
          ,("Cze",Czech,"kolik stojí dvě jízdenky","jedno jablko stojí jedno euro","tři jablka stojí pět eur")
          ,("Fre",French,"combien coûtent deux billets","une pomme coûte un euro","trois pommes coûtent cinq euros")
          ,("CmnHans",Mandarin,"两张车票要多少钱","一个苹果要一欧元","三个苹果要五欧元")] $ \(suffix,language,question,single,recombined) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        witness everyday presentation "PriceQuestion Two TravelTicket" question
        witness everyday presentation "PriceModel One Apple OneEuro" single
        witness everyday presentation "PriceModel Three Apple FiveEuros" recombined
    forM_ [("Eng",English,"one travel ticket please","three apples please")
          ,("Swe",Swedish,"en biljett tack","tre äpplen tack")
          ,("Ger",German,"eine Fahrkarte bitte","drei Äpfel bitte")
          ,("Fin",Finnish,"saisinko yhden matkalipun","saisinko kolme omenaa")
          ,("Cze",Czech,"jednu jízdenku prosím","tři jablka prosím")
          ,("Fre",French,"un billet s'il vous plaît","trois pommes s'il vous plaît")
          ,("CmnHans",Mandarin,"请给我一张车票","请给我三个苹果")] $ \(suffix,language,ticket,apples) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ [("QuantityRequest One TravelTicket",ticket),("QuantityRequest Three Apple",apples)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            parseWitness everyday presentation tree (if language == Finnish then finnishRequestTokens expected else expected)
    forM_ [("Eng",English,"I want to go to the hotel","I want to go to the toilets","how will you travel","I will travel by bus","I won't travel by train")
          ,("Swe",Swedish,"jag vill komma till hotellet","jag vill komma till toaletten","hur reser du","jag reser med buss","jag reser inte med tåg")
          ,("Ger",German,"ich will zum Hotel","ich will zur Toilette","wie reisen Sie","ich reise mit dem Bus","ich reise nicht mit dem Zug")
          ,("Fin",Finnish,"haluan mennä hotelliin","haluan mennä vessaan","miten matkustat","matkustan bussilla","en matkusta junalla")
          ,("Cze",Czech,"chci do hotelu","chci na toalety","jak cestujete","cestuji autobusem","necestuji vlakem")
          ,("Fre",French,"je veux aller à l'hôtel","je veux aller aux toilettes","comment voyagerez-vous","je voyagerai en bus","je ne voyagerai pas en train")
          ,("CmnHans",Mandarin,"我想去旅馆","我想去厕所","你怎么去","我坐公共汽车","我不坐火车")] $ \(suffix,language,hotel,toilet,question,bus,negative) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        surface everyday presentation "DestinationModel Hotel" hotel
        witness everyday presentation "DestinationModel Toilet" toilet
        surface everyday presentation "TransportQuestion" question
        parseWitness everyday presentation "TransportQuestion"
            (if language == French then "comment voyagerez &+ - &+ vous" else question)
        witness everyday presentation "TransportModel Bus" bus
        witness everyday presentation "TransportNegative Train" negative
    -- Number belongs to the place ("toilets" is plural in some languages), and
    -- the landmark takes the case its preposition requires.
    forM_ [("Eng",English,"where are the toilets","the toilets are here","the hotel is near the railway station","the railway station is near the hotel","the toilets aren't near the hotel")
          ,("Swe",Swedish,"var är toaletten","toaletten är här","hotellet är nära järnvägsstationen","järnvägsstationen är nära hotellet","toaletten är inte nära hotellet")
          ,("Ger",German,"wo ist die Toilette","die Toilette ist hier","das Hotel ist in der Nähe des Bahnhofes","der Bahnhof ist in der Nähe des Hotels","die Toilette ist nicht in der Nähe des Hotels")
          ,("Fin",Finnish,"missä vessa on","vessa on täällä","hotelli on lähellä rautatieasemaa","rautatieasema on lähellä hotellia","vessa ei ole lähellä hotellia")
          ,("Cze",Czech,"kde jsou toalety","toalety jsou tady","hotel je poblíž vlakového nádraží","vlakové nádraží je poblíž hotelu","toalety nejsou poblíž hotelu")
          ,("Fre",French,"où sont les toilettes","les toilettes sont ici","l'hôtel est près de la gare","la gare est près de l'hôtel","les toilettes ne sont pas près de l'hôtel")
          ,("CmnHans",Mandarin,"厕所在哪里","厕所在这里","旅馆在火车站附近","火车站在旅馆附近","厕所不在旅馆附近")] $ \(suffix,language,question,here,near,heldOut,negative) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        witness everyday presentation "LocationQuestion Toilet" question
        witness everyday presentation "LocationModel Toilet Here" here
        surface everyday presentation "LocationModel Hotel (Near Station)" near
        forM_ [("LocationModel Station (Near Hotel)",heldOut),("LocationNegative Toilet (Near Hotel)",negative)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            -- GF parser bug (see above) breaks "de l'hôtel", so the French parse
            -- checks below use landmarks without elision.
            unless (language == French) (parseWitness everyday presentation tree expected)
        if language == French then do
            witness everyday presentation "LocationModel Station (Near Toilet)" "la gare est près des toilettes"
            witness everyday presentation "LocationNegative Toilet (Near Station)" "les toilettes ne sont pas près de la gare"
        else pure ()
    forM_ [("Eng",English,"a cup of water please"),("Cze",Czech,"šálek vody prosím")
          ,("Ger",German,"eine Tasse Wasser bitte"),("Swe",Swedish,"en kopp vatten tack")
          ,("Fin",Finnish,"saisinko kupin vettä")
          ,("CmnHans",Mandarin,"请给我一杯水，用茶杯")] $ \(suffix,language,expected) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        surface everyday presentation "Request (Cup Water)" expected
        parseWitness everyday presentation "Request (Cup Water)" (if language == Finnish then finnishRequestTokens expected else expected)
    french <- right (profile everyday "PalaverEverydayFre" (Natural French))
    surface everyday french "Request (Cup Water)" "une tasse d'eau s'il vous plaît"
    -- The PGF parser needs GF's &+ tokens. Learner answers are compared with
    -- display forms instead, so the app needs no French tokenizer.
    parseWitness everyday french "Request (Cup Water)" "une tasse d' &+ eau s'il vous plaît"
    czech <- right (profile everyday "PalaverEverydayCze" (Natural Czech))
    surface everyday czech "ServingName (Glass Water)" "sklenice vody"
    witness everyday czech "Request (Glass Water)" "sklenici vody prosím"
    pinyin <- right (profile everyday "PalaverEverydayCmnPinyin" MandarinPinyin)
    surface everyday pinyin "Request (Cup Water)" "qǐng gěi wǒ yì bēi shuǐ, yòng chábēi"
    parseWitness everyday pinyin "Request (Cup Water)" "qǐng gěi wǒ yì bēi shuǐ &+ , yòng chábēi"
    chinese <- right (profile everyday "PalaverEverydayCmnHans" (Natural Mandarin))
    witness everyday chinese "Request (Glass Water)" "请给我一杯水，用玻璃杯"
    surface everyday chinese "ServingName (Cup Tea)" "一杯茶，用茶杯"
    forM_ [("Eng",English,"do you have water","do you have water","we don't have water","we don't have water")
          ,("Cze",Czech,"máte vodu","máte vodu","nemáme vodu","nemáme vodu")
          ,("Fin",Finnish,"onko teillä vettä","on &+ ko teillä vettä","meillä ei ole vettä","meillä ei ole vettä")
          ,("Ger",German,"haben Sie Wasser","haben Sie Wasser","wir haben kein Wasser","wir haben kein Wasser")
          ,("Swe",Swedish,"har ni vatten","har ni vatten","vi har inte vatten","vi har inte vatten")
          ,("Fre",French,"vous avez de l'eau","vous avez de l' &+ eau","nous n'avons pas d'eau","nous n' &+ avons pas d' &+ eau")
          ,("CmnHans",Mandarin,"有水吗","有水吗","没有水","没有水")] $ \(suffix,language,question,questionTokens,negative,negativeTokens) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        surface everyday presentation "AvailabilityQuestion Water" question
        parseWitness everyday presentation "AvailabilityQuestion Water" questionTokens
        surface everyday presentation "UnavailableReply Water" negative
        parseWitness everyday presentation "UnavailableReply Water" negativeTokens
    forM_ [("Eng",English,"I like water","I like water","I don't like water","I don't like water","the bill please","the bill please")
          ,("Cze",Czech,"mám rád vodu","mám rád vodu","nemám rád vodu","nemám rád vodu","účet prosím","účet prosím")
          ,("Fin",Finnish,"pidän vedestä","pidän vedestä","en pidä vedestä","en pidä vedestä","saisinko laskun","saisin &+ ko laskun")
          ,("Ger",German,"ich mag Wasser","ich mag Wasser","ich mag Wasser nicht","ich mag Wasser nicht","die Rechnung bitte","die Rechnung bitte")
          ,("Swe",Swedish,"jag tycker om vatten","jag tycker om vatten","jag tycker inte om vatten","jag tycker inte om vatten","notan tack","notan tack")
          ,("Fre",French,"j'aime l'eau","j' &+ aime l' &+ eau","je n'aime pas l'eau","je n' &+ aime pas l' &+ eau","l'addition s'il vous plaît","l' addition s'il vous plaît")
          ,("CmnHans",Mandarin,"我喜欢水","我喜欢水","我不喜欢水","我不喜欢水","请结账","请结账")] $ \(suffix,language,positive,positiveTokens,negative,negativeTokens,bill,billTokens) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ [("PreferenceModel (Like Water)",positive,positiveTokens)
              ,("PreferenceModel (DoNotLike Water)",negative,negativeTokens)
              ,("RequestBill",bill,billTokens)] $ \(tree,expected,tokens) -> do
            surface everyday presentation tree expected
            parseWitness everyday presentation tree tokens
    -- BriefBill is a fixed expression with separate tokens, so it parses
    -- without &+.
    parseWitness everyday french "BriefBill" "l' addition"
    parseWitness everyday czech "PreferenceAnswers (Like Water)" "mám rád vodu"
    parseWitness everyday czech "PreferenceAnswers (Like Water)" "mám ráda vodu"
    parseWitness everyday czech "PreferenceAnswers (DoNotLike Water)" "já nemám ráda vodu"
    finnish <- right (profile everyday "PalaverEverydayFin" (Natural Finnish))
    parseWitness everyday finnish "PreferenceAnswers (DoNotLike Water)" "minä en pidä vedestä"
    forM_ [("Eng",English,"what is your name","what is your name","my name is","my name is","repeat that please","speak more slowly please")
          ,("Cze",Czech,"jak se jmenujete","jak se jmenujete","jmenuji se","jmenuji se","zopakujte to prosím","mluvte pomaleji prosím")
          ,("Fin",Finnish,"mikä nimesi on","mikä nime &+ si on","nimeni on","nime &+ ni on","voisitko toistaa","voisitko puhua hitaammin")
          ,("Ger",German,"wie heißen Sie","wie heißen Sie","ich heiße","ich heiße","wiederholen Sie das bitte","sprechen Sie langsamer bitte")
          ,("Swe",Swedish,"vad heter du","vad heter du","jag heter","jag heter","upprepa det tack","tala långsammare tack")
          ,("Fre",French,"comment vous appelez-vous","comment vous appelez &+ - &+ vous","je m'appelle","je m' &+ appelle","répétez cela s'il vous plaît","parlez plus lentement s'il vous plaît")
          ,("CmnHans",Mandarin,"你叫什么","你叫什么","我叫","我叫","请再说一遍","请说得慢一点")] $ \(suffix,language,question,questionTokens,intro,introTokens,repeatSpeech,slowerSpeech) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        surface everyday presentation "NameQuestion" question
        parseWitness everyday presentation "NameQuestion" questionTokens
        forM_ [("RepairModel RepeatSpeech",repeatSpeech),("RepairModel SlowerSpeech",slowerSpeech)] $ \(tree,expected) -> do
            surface everyday presentation tree expected
            parseWitness everyday presentation tree (if language == Finnish then finnishRequestTokens expected else expected)
        forM_ [("Lina","莉娜"),("Omar","奥马尔")] $ \(name,hanName) -> do
            let suffixName = if language == Mandarin then hanName else " " <> name
            surface everyday presentation ("NameReply " <> name) (intro <> suffixName)
            parseWitness everyday presentation ("NameReply " <> name) (introTokens <> suffixName)
    parseWitness everyday czech "NameReplyAnswers Omar" "jsem Omar"
    parseWitness everyday finnish "NameReplyAnswers Omar" "olen Omar"
    parseWitness everyday french "NameQuestionAnswers" "comment tu t' &+ appelles"
    parseWitness everyday french "NameReplyAnswers Omar" "je suis Omar"
    let personalTrees = ["OriginQuestion","ResidenceQuestion","OriginModel Finland","OriginModel Germany"
            ,"ResidenceModel Helsinki","ResidenceModel Berlin","CountryResidence Germany","CityOrigin Berlin"]
    forM_ [("Eng",English,["which country do you come from","which city do you live in","I am from Finland","I am from Germany"
                        ,"I live in Helsinki","I live in Berlin","I live in Germany","I am from Berlin"])
          ,("Cze",Czech,["z které země jste","v kterém městě bydlíte","jsem z Finska","jsem z Německa"
                        ,"bydlím v Helsinkách","bydlím v Berlíně","bydlím v Německu","jsem z Berlína"])
          ,("Fin",Finnish,["mistä maasta olet","missä kaupungissa asut","olen Suomesta","olen Saksasta"
                        ,"asun Helsingissä","asun Berliinissä","asun Saksassa","olen Berliinistä"])
          ,("Ger",German,["aus welchem Land kommen Sie","in welcher Stadt wohnen Sie","ich komme aus Finnland","ich komme aus Deutschland"
                        ,"ich wohne in Helsinki","ich wohne in Berlin","ich wohne in Deutschland","ich komme aus Berlin"])
          ,("Swe",Swedish,["vilket land kommer du från","vilken stad bor du i","jag kommer från Finland","jag kommer från Tyskland"
                        ,"jag bor i Helsingfors","jag bor i Berlin","jag bor i Tyskland","jag kommer från Berlin"])
          ,("Fre",French,["de quel pays venez-vous","dans quelle ville habitez-vous","je viens de Finlande","je viens d'Allemagne"
                        ,"j'habite à Helsinki","j'habite à Berlin","j'habite en Allemagne","je viens de Berlin"])
          ,("CmnHans",Mandarin,["你来自哪个国家","你住在哪个城市","我来自芬兰","我来自德国"
                                 ,"我住在赫尔辛基","我住在柏林","我住在德国","我来自柏林"])] $ \(suffix,language,expected) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        unless (length expected == length personalTrees) (fail "Incomplete personal-place fixture")
        forM_ (zip personalTrees expected) $ \(tree,form) -> do
            let tokens = if language == French
                    then T.replace "-" " &+ - &+ " (T.replace "'" "' &+ " form)
                    else form
            surface everyday presentation tree form
            parseWitness everyday presentation tree tokens
    let languageTrees = ["LanguagesQuestion","LanguageModel FinnishLanguage","LanguageModel GermanLanguage"
            ,"LanguageModel EnglishLanguage","LanguageShort FinnishLanguage","LanguageNegative FinnishLanguage"]
    forM_ [("Eng",English,["which languages do you speak","I speak Finnish","I speak German","I speak English","Finnish","I don't speak Finnish"])
          ,("Swe",Swedish,["vilka språk talar du","jag talar finska","jag talar tyska","jag talar engelska","finska","jag talar inte finska"])
          ,("Ger",German,["welche Sprachen sprechen Sie","ich spreche Finnisch","ich spreche Deutsch","ich spreche Englisch","Finnisch","ich spreche kein Finnisch"])
          ,("Fin",Finnish,["mitä kieliä puhut","puhun suomea","puhun saksaa","puhun englantia","suomea","en puhu suomea"])
          ,("Cze",Czech,["kterými jazyky mluvíte","mluvím finsky","mluvím německy","mluvím anglicky","finsky","nemluvím finsky"])
          ,("Fre",French,["quelles langues parlez-vous","je parle finnois","je parle allemand","je parle anglais","finnois","je ne parle pas finnois"])
          ,("CmnHans",Mandarin,["你会说哪些语言","我会说芬兰语","我会说德语","我会说英语","芬兰语","我不会说芬兰语"])] $ \(suffix,language,expected) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ (zip languageTrees expected) $ \(tree,form) -> do
            -- No surface check: this short reply has several valid word orders.
            if tree == "LanguageShort FinnishLanguage" then pure () else surface everyday presentation tree form
            parseWitness everyday presentation tree (if language == French then T.replace "-" " &+ - &+ " form else form)
    let roleInterestTrees = ["RoleQuestion","RoleModel Student","RoleModel Teacher","InterestQuestion"
            ,"InterestModel Reading","InterestModel Walking","RoleNegative Teacher","InterestNegative Reading","InterestShort Walking"]
    forM_ [("Eng",English,["what do you do","I am a university student","I am a teacher","what do you like to do"
            ,"I like reading","I like going for walks","I am not a teacher","I don't like reading","going for walks"])
          ,("Swe",Swedish,["vad gör du","jag är högskolestudent","jag är lärare","vad gillar du att göra"
            ,"jag tycker om att läsa","jag tycker om att promenera","jag är inte lärare","jag tycker inte om att läsa","att promenera"])
          ,("Ger",German,["was machen Sie","ich bin Student","ich bin Lehrer","was machen Sie gern"
            ,"ich lese gern","ich gehe gern spazieren","ich bin kein Lehrer","ich lese nicht gern","spazieren gehen"])
          ,("Fin",Finnish,["mitä teet","olen korkeakouluopiskelija","olen opettaja","mistä pidät"
            ,"pidän lukemisesta","pidän kävelystä","en ole opettaja","en pidä lukemisesta","kävelystä"])
          ,("Cze",Czech,["co děláte","jsem vysokoškolský student","jsem učitel","co vás baví"
            ,"čtení mě baví","procházky mě baví","nejsem učitel","čtení mě nebaví","procházky"])
          ,("Fre",French,["que faites-vous","je suis étudiant","je suis enseignant","qu'aimez-vous faire"
            ,"j'aime lire","j'aime me promener","je ne suis pas enseignant","je n'aime pas lire","me promener"])
          ,("CmnHans",Mandarin,["你做什么","我是大学生","我是老师","你喜欢做什么"
            ,"我喜欢阅读","我喜欢散步","我不是老师","我不喜欢阅读","散步"])] $ \(suffix,language,expected) -> do
        presentation <- right (profile everyday ("PalaverEveryday" <> suffix) (Natural language))
        forM_ (zip roleInterestTrees expected) $ \(tree,form) -> do
            -- No surface check: GF produces both gender forms for this reply.
            if tree == "RoleNegative Teacher" then pure () else surface everyday presentation tree form
            let tokens = if language == French then T.replace "-" " &+ - &+ " (T.replace "'" "' &+ " form) else form
                -- GF parser bug (see above): parse "qu'" without the &+.
                -- Grading uses the display form, not these tokens.
                parseTokens = if language == French && tree == "InterestQuestion"
                    then T.replace "qu' &+" "qu'" tokens else tokens
            parseWitness everyday presentation tree parseTokens

-- The parser expects the Finnish question suffix -ko as a separate bound token.
finnishRequestTokens :: Text -> Text
finnishRequestTokens = T.replace "saisinko" "saisin &+ ko" . T.replace "voisitko" "voisit &+ ko"

witness :: Grammar -> Profile -> Text -> Text -> IO ()
witness grammar presentation source expected = do
    surface grammar presentation source expected
    parseWitness grammar presentation source expected

parseWitness :: Grammar -> Profile -> Text -> Text -> IO ()
parseWitness grammar presentation source input = do
    expr <- right (checkExpression grammar source)
    found <- right =<< recognizeChecked grammar presentation expr input
    assertEqual (show (profileName presentation,source)) ExpectedTreeFound found

-- Linearization only. Use it alone for forms that lose information (short
-- replies, some address forms) and can't be parsed back to one tree.
surface :: Grammar -> Profile -> Text -> Text -> IO ()
surface grammar presentation source expected = do
    expr <- right (checkExpression grammar source)
    actual <- right =<< linearizeChecked grammar presentation expr
    assertEqual (T.unpack source) expected actual
