module Communication (tests) where

import Palaver.GF.Presentation (Presentation (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Palaver.Content.Load (LoadedContent (..))
import Palaver.Content.Course (courseTasks, unCourseId, unLessonId, unStepId)
import Palaver.Exercise.Task (PreparedTask (PreparedCommunication))
import TestSupport (left, right)
import Palaver.Language (Language (..), languageTag)
import Control.Monad (forM_, void, when)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication
import Palaver.Content.Communication.Address
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.Content.Communication.Response
import Palaver.Content.Vocabulary
import Palaver.GF.Resources

tests :: IO LoadedContent -> TestTree
tests published = testGroup "communication"
    [ testCase "published cases" (published >>= checkPublishedCases)
    , testCase "availability" (get >>= checkAvailability)
    , testCase "spoken languages" (get >>= checkSpokenLanguages)
    , testCase "personal questions" (get >>= checkPersonalQuestions)
    , testCase "location" (get >>= checkLocation)
    , testCase "transport" (get >>= checkTransport)
    , testCase "quantities" (get >>= checkQuantities)
    , testCase "prices" (get >>= checkPrices)
    , testCase "identification" (get >>= checkIdentification)
    , testCase "clock times" (get >>= checkClockTimes)
    , testCase "meetings" (get >>= checkMeetings)
    , testCase "rooms and help" (get >>= checkRoomsAndHelp)
    , testCase "numeric spacing" (get >>= checkNumericSpacing)
    , testCase "preferences" (get >>= checkPreferences)
    , testCase "names and repairs" (get >>= checkNamesAndRepairs)
    , testCase "introductions" (get >>= checkIntroductions)
    , testCase "servings and answer policies" (get >>= checkServingsAndAnswerPolicies)
    , testCase "short responses" (get >>= checkShortResponses)
    , testCase "form of address" (get >>= checkFormOfAddress)
    , testCase "review selection" (get >>= checkReviewSelection)
    ]
  where
    get = loadedRegistry <$> published
    possession = ResponseTask ShortEcho (ResponseCase Possession "book_N") TypedRecall
    membership = ResponseTask ShortEcho (ResponseCase Membership "student_N") TypedRecall
    property = ResponseTask ShortEcho (ResponseCase Property "tired_A") TypedRecall
    heldOut = ResponseTask ShortEcho (ResponseCase Possession "apple_N") TypedRecall
    contrast = ResponseTask ShortEcho (ResponseCase Property "cold_A") TypedRecall
    address = AddressTask ProduceAddress (AddressCase OnePerson Respectful "come_V") MentalRecall
    plural convention = AddressTask ProduceAddress (AddressCase SeveralPeople convention "come_V") MentalRecall
    recognition = AddressTask RecognizeAddress (AddressCase OnePerson Respectful "come_V") Recognition
    compact = ResponseTask (ContextualReply Affirmative) (ResponseCase Possession "book_N") MentalRecall
    languages = [English,Swedish,German,Finnish,Czech,French,Mandarin]
    checkPublishedCases content =
        forM_ cases $ \(course,lesson,step,cue,material) -> do
            let label = T.unpack (T.intercalate "/" [unCourseId course,unLessonId lesson,unStepId step,languageTag cue])
            assertEqual (label <> " model achieves its goal") (Just Achieved) (classifyAnswer material (partText (materialModel material)))
            assertEqual (label <> " unknown input") Nothing (classifyAnswer material "unreviewed answer")
      where
        cases = [(course,lesson,step,cue,material)
                | (course,compiled) <- Map.toList (loadedCourses content)
                , ((lesson,step),PreparedCommunication (EverydayTask _ TypedRecall) presentations) <- Map.toList (courseTasks compiled)
                , (cue,material) <- Map.toList presentations]
    checkAvailability registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let reply = EverydayTask (ReplyAvailability Available Tea) TypedRecall
                targetForm expression = right (preparedSurface registry (GrammarRequest EverydayGrammar (Natural target) expression))
            positive <- prepare registry target cue reply
            negative <- prepare registry target cue (EverydayTask (ReplyAvailability Unavailable Tea) TypedRecall)
            question <- prepare registry target cue (EverydayTask (AskAvailability Tea) TypedRecall)
            forM_ [(positive,Available),(negative,Unavailable)] $ \(material,availability) -> do
                short <- targetForm (availabilityShort availability)
                otherPolarity <- targetForm (availabilityShort (opposite availability))
                wrongDrink <- targetForm (availabilityReply availability Coffee)
                assertEqual "a short reply succeeds in its visible question context: classification" (Just Achieved) (classifyAnswer material short)
                assertBool "a short reply succeeds in its visible question context: visible context" (not (null (materialContext material)))
                assertEqual "opposite polarity conflicts" (Just Conflicting) (classifyAnswer material otherPolarity)
                assertEqual "a full reply about another drink conflicts" (Just Conflicting) (classifyAnswer material wrongDrink)
                assertEqual "a question does not answer the availability request" (Just Conflicting) (classifyAnswer material (partText (materialModel question)))
            assertBool "the visible cue distinguishes opposite replies: prompts differ" (materialPrompt positive /= materialPrompt negative)
            assertEqual "the visible cue distinguishes opposite replies: shared context" (materialContext positive) (materialContext negative)
            assertEqual "a statement does not perform the requested question" (Just Conflicting) (classifyAnswer question (partText (materialModel positive)))
    checkSpokenLanguages registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            question <- prepare registry target cue (EverydayTask AskLanguages TypedRecall)
            questionForms <- forms "LanguagesQuestionAnswers"
            assertEqual "spoken-language questions accept reviewed address variants"
                [] (misclassified question (Just Achieved) questionForms)
            forM_ [FinnishLanguage,GermanLanguage,EnglishLanguage] $ \language -> do
                reply <- prepare registry target cue (EverydayTask (SpeakLanguage language) TypedRecall)
                full <- forms (languageForm "LanguageAnswers" language)
                short <- forms (languageForm "LanguageShort" language)
                negative <- forms (languageForm "LanguageNegative" language)
                others <- concat <$> traverse (forms . languageForm "LanguageAnswers") (otherLanguages language)
                assertEqual "speaking replies preserve their context, language and polarity: context" [materialModel question] (materialContext reply)
                assertEqual "speaking replies preserve their context, language and polarity: full" [] (misclassified reply (Just Achieved) full)
                assertEqual "speaking replies preserve their context, language and polarity: short" [] (misclassified reply (Just AppropriateAlternative) short)
                assertEqual "speaking replies preserve their context, language and polarity: conflicting" [] (misclassified reply (Just Conflicting) (negative <> others))
    checkPersonalQuestions registry = do
        forM_ [(AskLanguages,"你会说哪些语言？","Nǐ huì shuō nǎxiē yǔyán?")
              ,(SpeakLanguage FinnishLanguage,"我会说芬兰语","wǒ huì shuō fēnlányǔ")
              ,(SpeakLanguage GermanLanguage,"我会说德语","wǒ huì shuō déyǔ")
              ,(SpeakLanguage EnglishLanguage,"我会说英语","wǒ huì shuō yīngyǔ")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "language models have matching Mandarin and pinyin word order" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
            assertEqual "the displayed Mandarin model achieves its objective" (Just Achieved) (classifyAnswer material han)
            when (selected == AskLanguages) $
                assertEqual "the polite Mandarin language question achieves its objective" (Just Achieved) (classifyAnswer material "您会说哪些语言？")
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            forM_ [(AskRole,"RoleQuestionAnswers","InterestQuestionAnswers"),(AskInterests,"InterestQuestionAnswers","RoleQuestionAnswers")] $ \(selected,intended,other) -> do
                material <- prepare registry target cue (EverydayTask selected TypedRecall)
                accepted <- forms intended
                wrong <- forms other
                assertEqual "work/study and enjoyment questions stay distinct: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "work/study and enjoyment questions stay distinct: conflicting" [] (misclassified material (Just Conflicting) wrong)
            forM_ [(GiveRole Student,"Role","Student","Teacher",AskRole)
                  ,(GiveRole Teacher,"Role","Teacher","Student",AskRole)
                  ,(EnjoyActivity Reading,"Interest","Reading","Walking",AskInterests)
                  ,(EnjoyActivity Walking,"Interest","Walking","Reading",AskInterests)] $ \(selected,projection,value,other,ask) -> do
                material <- prepare registry target cue (EverydayTask selected TypedRecall)
                question <- prepare registry target cue (EverydayTask ask TypedRecall)
                accepted <- forms (projection <> "Answers " <> value)
                short <- forms (projection <> "Short " <> value)
                negative <- forms (projection <> "Negative " <> value)
                wrong <- forms (projection <> "Answers " <> other)
                assertEqual "roles and interests retain variants, contextual fragments and contrasts across cues: context" [materialModel question] (materialContext material)
                assertEqual "roles and interests retain variants, contextual fragments and contrasts across cues: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "roles and interests retain variants, contextual fragments and contrasts across cues: short" [] (misclassified material (Just AppropriateAlternative) short)
                assertEqual "roles and interests retain variants, contextual fragments and contrasts across cues: conflicting" [] (misclassified material (Just Conflicting) (negative <> wrong))
        forM_ [(Czech,"jsem vysokoškolská studentka","jsem učitelka")
              ,(German,"ich bin Studentin","ich bin Lehrerin")
              ,(French,"je suis étudiante","je suis enseignante")] $ \(target,student,teacher) -> do
            forM_ [(Student,student),(Teacher,teacher)] $ \(role,answer) -> do
                material <- prepare registry target English (EverydayTask (GiveRole role) TypedRecall)
                assertEqual "reviewed feminine roles achieve without an inferred speaker gender" (Just Achieved) (classifyAnswer material answer)
        forM_ [(English,"I can read"),(German,"ich kann lesen"),(Mandarin,"我会阅读")] $ \(target,ability) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (EnjoyActivity Reading) TypedRecall)
            assertEqual "unreviewed ability does not count as enjoyment" Nothing (classifyAnswer material ability)
        forM_ [(AskRole,"你做什么？","Nǐ zuò shénme?")
              ,(GiveRole Student,"我是大学生","wǒ shì dàxuéshēng")
              ,(GiveRole Teacher,"我是老师","wǒ shì lǎoshī")
              ,(AskInterests,"你喜欢做什么？","Nǐ xǐhuan zuò shénme?")
              ,(EnjoyActivity Reading,"我喜欢阅读","wǒ xǐhuan yuèdú")
              ,(EnjoyActivity Walking,"我喜欢散步","wǒ xǐhuan sànbù")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "role and interest pinyin follows the complete canonical utterance" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkLocation registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            forM_ [(Hotel,Here),(Hotel,Near Station),(Toilet,Here),(Toilet,Near Station)] $ \(place,location) -> do
                material <- prepare registry target cue (EverydayTask (GiveLocation place location) TypedRecall)
                accepted <- forms (locationForm "LocationAnswers" place location)
                short <- forms ("LocationShort " <> locationTree location)
                negative <- forms (locationForm "LocationNegative" place location)
                question <- forms (placeForm "LocationQuestion" place)
                wrongLandmark <- forms (locationForm "LocationAnswers" place (Near (if place == Hotel then Toilet else Hotel)))
                wrongSubject <- forms (locationForm "LocationModel" (if place == Hotel then Toilet else Hotel) location)
                assertEqual "location recall preserves the named place, relation and landmark with visible sentence practice: context" 1 (length (materialContext material))
                assertEqual "location recall preserves the named place, relation and landmark with visible sentence practice: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "location recall preserves the named place, relation and landmark with visible sentence practice: short" [] (misclassified material (Just AppropriateAlternative) short)
                assertEqual "location recall preserves the named place, relation and landmark with visible sentence practice: conflicting" [] (misclassified material (Just Conflicting) (negative <> question <> wrongLandmark <> wrongSubject))
            void (left (prepareCommunication registry Map.empty target [cue] (EverydayTask (GiveLocation Hotel (Near Hotel)) TypedRecall))) -- self-location cannot prepare as a legitimate exercise
        germanLocation <- prepare registry German English (EverydayTask (GiveLocation Hotel (Near Station)) TypedRecall)
        assertEqual "both standard German station genitives achieve"
            [] (misclassified germanLocation (Just Achieved)
                ["das Hotel ist in der Nähe des Bahnhofes","das Hotel ist in der Nähe des Bahnhofs"])
        chineseLocation <- prepare registry Mandarin English (EverydayTask (GiveLocation Hotel (Near Station)) TypedRecall)
        assertEqual "a Mandarin locative predicate can omit the understood subject: predicate" (Just Achieved) (classifyAnswer chineseLocation "在火车站附近")
        assertEqual "a Mandarin locative predicate can omit the understood subject: fragment" (Just AppropriateAlternative) (classifyAnswer chineseLocation "火车站附近")
        forM_ [(English,"I am going to the hotel"),(Mandarin,"我去旅馆")] $ \(target,destination) -> do
            location <- prepare registry target (if target == English then German else English) (EverydayTask (GiveLocation Hotel Here) TypedRecall)
            assertEqual "an unreviewed destination is not credited as a place's location" Nothing (classifyAnswer location destination)
        forM_ [(AskLocation Station,"火车站在哪里？","Huǒchēzhàn zài nǎlǐ?")
              ,(AskLocation Toilet,"厕所在哪里？","Cèsuǒ zài nǎlǐ?")
              ,(GiveLocation Hotel Here,"旅馆在这里","lǚguǎn zài zhèlǐ")
              ,(GiveLocation Hotel (Near Station),"旅馆在火车站附近","lǚguǎn zài huǒchēzhàn fùjìn")
              ,(GiveLocation Toilet Here,"厕所在这里","cèsuǒ zài zhèlǐ")
              ,(GiveLocation Toilet (Near Station),"厕所在火车站附近","cèsuǒ zài huǒchēzhàn fùjìn")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "location pinyin follows the complete canonical utterance" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkTransport registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
                check selected accepted short conflicting = do
                    material <- prepare registry target cue (EverydayTask selected TypedRecall)
                    full <- forms accepted
                    brief <- forms short
                    wrong <- concat <$> traverse forms conflicting
                    assertEqual "travel keeps destination, current location and means distinct: accepted" [] (misclassified material (Just Achieved) full)
                    assertEqual "travel keeps destination, current location and means distinct: short" [] (misclassified material (Just AppropriateAlternative) brief)
                    assertEqual "travel keeps destination, current location and means distinct: conflicting" [] (misclassified material (Just Conflicting) wrong)
            forM_ [Station,Hotel] $ \place -> check (GiveDestination place)
                (placeForm "DestinationAnswers" place) (placeForm "DestinationShort" place)
                [placeForm "DestinationNegative" place,placeForm "SpeakerAtPlace" place
                ,placeForm "DestinationAnswers" (if place == Hotel then Station else Hotel),placeForm "LocationQuestion" place]
            forM_ [Bus,Train] $ \mode -> do
                check (TravelBy mode) (transportForm "TransportAnswers" mode) (transportForm "TransportShort" mode)
                    [transportForm "TransportNegative" mode,transportForm "TransportAnswers" (otherTransport mode)
                    ,"DestinationAnswers Station","TransportQuestionAnswers"]
                material <- prepare registry target cue (EverydayTask (TravelBy mode) TypedRecall)
                assertEqual "upcoming trip and sentence requirement are visible before answering: context" 1 (length (materialContext material))
            question <- prepare registry target cue (EverydayTask AskTransport TypedRecall)
            variants <- forms "TransportQuestionAnswers"
            assertEqual "reviewed address variants ask the same transport question" [] (misclassified question (Just Achieved) variants)
        forM_ [(GiveDestination Station,"我想去火车站","wǒ xiǎng qù huǒchēzhàn")
              ,(GiveDestination Hotel,"我想去旅馆","wǒ xiǎng qù lǚguǎn")
              ,(AskTransport,"你怎么去？","Nǐ zěnme qù?")
              ,(TravelBy Bus,"我坐公共汽车","wǒ zuò gōnggòng qìchē")
              ,(TravelBy Train,"我坐火车","wǒ zuò huǒchē")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "travel pinyin follows the canonical utterance" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkQuantities registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms count item = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) (quantityForm "QuantityAnswers" count item)))
            forM_ [(One,Apple),(Two,Apple),(Two,TravelTicket),(Three,TravelTicket),(Three,Apple)] $ \(count,item) -> do
                material <- prepare registry target cue (EverydayTask (RequestQuantity count item) TypedRecall)
                accepted <- forms count item
                wrongCount <- concat <$> traverse (`forms` item) (filter (/= count) [One,Two,Three])
                wrongItem <- forms count (if item == Apple then TravelTicket else Apple)
                assertEqual "quantity requests preserve count and item, with brief and digit alternatives: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "quantity requests preserve count and item, with brief and digit alternatives: conflicting" [] (misclassified material (Just Conflicting) (wrongCount <> wrongItem))
        forM_ [(English,"2 apples, please!"),(Swedish,"2 äpplen, tack!"),(German,"2 Äpfel, bitte!")
              ,(Finnish,"2 omenaa, kiitos!"),(Czech,"2 jablka, prosím!"),(French,"2 pommes, s’il vous plaît !")
              ,(Mandarin,"请给我 2 个苹果！")] $ \(target,digits) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (RequestQuantity Two Apple) TypedRecall)
            assertEqual "reviewed written numerals and harmless punctuation achieve" (Just Achieved) (classifyAnswer material digits)
        forM_ [(English,["1.2 apples please","-2 apples please","2 kg apples please"])
              ,(Mandarin,["请给我1.2个苹果","请给我1 2个苹果","请给我2公斤苹果"])] $ \(target,unreviewed) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (RequestQuantity Two Apple) TypedRecall)
            assertEqual "different numeric values and weight units never acquire credit through normalization"
                [] (misclassified material Nothing unreviewed)
        germanApple <- prepare registry German English (EverydayTask (RequestQuantity One Apple) TypedRecall)
        assertEqual "German request fragments use accusative without adding emphatic single: model" "einen Apfel bitte" (partText (materialModel germanApple))
        assertEqual "German request fragments use accusative without adding emphatic single: digit" (Just Achieved) (classifyAnswer germanApple "1 Apfel, bitte!")
        assertEqual "German request fragments use accusative without adding emphatic single: nominative" Nothing (classifyAnswer germanApple "ein Apfel bitte")
        forM_ [(One,Apple,"请给我一个苹果","qǐng gěi wǒ yí ge píngguǒ")
              ,(Two,Apple,"请给我两个苹果","qǐng gěi wǒ liǎng ge píngguǒ")
              ,(Two,TravelTicket,"请给我两张车票","qǐng gěi wǒ liǎng zhāng chēpiào")
              ,(Three,TravelTicket,"请给我三张车票","qǐng gěi wǒ sān zhāng chēpiào")
              ,(Three,Apple,"请给我三个苹果","qǐng gěi wǒ sān ge píngguǒ")] $ \(count,item,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask (RequestQuantity count item) TypedRecall)
            assertEqual "quantity pinyin follows the canonical classifier and numeral" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkPrices registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms expression = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) expression))
            material <- prepare registry target cue (EverydayTask (GivePrice Two TravelTicket FiveEuros) TypedRecall)
            accepted <- forms "PriceAnswers Two TravelTicket FiveEuros"
            short <- forms "PriceShort FiveEuros"
            conflicts <- concat <$> traverse forms ["PriceAnswers Two TravelTicket TenEuros","PriceAnswers One TravelTicket FiveEuros","PriceAnswers Two Apple FiveEuros","PriceShort TwoEuros","PriceQuestionAnswers Two TravelTicket"]
            assertEqual "price assessment retains the bundle, amount and speech act: accepted" [] (misclassified material (Just Achieved) accepted)
            assertEqual "price assessment retains the bundle, amount and speech act: short" [] (misclassified material (Just AppropriateAlternative) short)
            assertEqual "price assessment retains the bundle, amount and speech act: conflicting" [] (misclassified material (Just Conflicting) conflicts)
            assertEqual "total price, currency, ticket context and sentence requirement precede the answer: context" 1 (length (materialContext material))
        forM_ [(English,"one apple costs 2 euros","2 euros","one apple costs 0.2 euros")
              ,(Swedish,"ett äpple kostar 2 euro","2 euro","ett äpple kostar 0,2 euro")
              ,(German,"ein Apfel kostet 2 Euro","2 Euro","ein Apfel kostet 0,2 Euro")
              ,(Finnish,"yksi omena maksaa 2 euroa","2 euroa","yksi omena maksaa 0,2 euroa")
              ,(Czech,"jedno jablko stojí 2 eura","2 eura","jedno jablko stojí 0,2 eura")
              ,(French,"une pomme coûte 2 euros","2 euros","une pomme coûte 0,2 euros")
              ,(Mandarin,"一个苹果要2欧元","2欧元","一个苹果要0.2欧元")] $ \(target,digits,short,decimal) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (GivePrice One Apple TwoEuros) TypedRecall)
            assertEqual "reviewed digit amounts achieve; a correct amount alone is a short alternative: digits" (Just Achieved) (classifyAnswer material digits)
            assertEqual "reviewed digit amounts achieve; a correct amount alone is a short alternative: short" (Just AppropriateAlternative) (classifyAnswer material short)
            assertEqual "unreviewed decimal amounts cannot normalize into an integer price" Nothing (classifyAnswer material decimal)
        englishPrice <- prepare registry English German (EverydayTask (GivePrice Two TravelTicket FiveEuros) TypedRecall)
        forM_ ["two travel tickets cost five dollars","two travel tickets cost five cents","two travel tickets cost five euros each","two travel tickets cost -5 euros"] $ \answer ->
            assertEqual "currency, unit-price and sign changes cannot acquire credit" Nothing (classifyAnswer englishPrice answer)
        forM_ [(AskPrice One Apple,"一个苹果要多少钱？","Yí ge píngguǒ yào duōshǎo qián?")
              ,(AskPrice Two TravelTicket,"两张车票要多少钱？","Liǎng zhāng chēpiào yào duōshǎo qián?")
              ,(GivePrice One Apple OneEuro,"一个苹果要一欧元","yí ge píngguǒ yào yì ōuyuán")
              ,(GivePrice One Apple TwoEuros,"一个苹果要两欧元","yí ge píngguǒ yào liǎng ōuyuán")
              ,(GivePrice Two TravelTicket FiveEuros,"两张车票要五欧元","liǎng zhāng chēpiào yào wǔ ōuyuán")
              ,(GivePrice Two TravelTicket TenEuros,"两张车票要十欧元","liǎng zhāng chēpiào yào shí ōuyuán")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "price pinyin matches the entire canonical utterance" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkIdentification registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue ->
            forM_ [(position,item) | position <- [CloseBy,OverThere],item <- [Apple,TravelTicket]] $ \(position,item) -> do
                let forms expression = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) expression))
                material <- prepare registry target cue (EverydayTask (IdentifyItem position item) TypedRecall)
                accepted <- forms (identificationForm "IdentificationAnswers" position item)
                short <- forms ("IdentificationShort " <> shopItemTree item)
                wrong <- concat <$> traverse forms
                    [identificationForm projection position other | (projection,other) <-
                        [("IdentificationNegative",item),("IdentificationAnswers",if item == Apple then TravelTicket else Apple)]]
                assertEqual "identification accepts reviewed reference, distinguishes fragments and checks item/polarity: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "identification accepts reviewed reference, distinguishes fragments and checks item/polarity: short" [] (misclassified material (Just AppropriateAlternative) short)
                assertEqual "identification accepts reviewed reference, distinguishes fragments and checks item/polarity: conflicting" [] (misclassified material (Just Conflicting) wrong)
                assertEqual "pointing position and sentence requirement are visible without optional help: help" Nothing (materialHelp material)
        forM_ [(English,"it is an apple"),(Swedish,"det är ett äpple"),(German,"das ist ein Apfel")
              ,(Finnish,"se on omena"),(Czech,"to je jablko"),(French,"c’est une pomme"),(Mandarin,"这是苹果")] $ \(target,neutral) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (IdentifyItem CloseBy Apple) TypedRecall)
            assertEqual "reviewed neutral or shorter identification achieves the communicative objective" (Just Achieved) (classifyAnswer material neutral)
        chineseIdentification <- prepare registry Mandarin English (EverydayTask (IdentifyItem CloseBy Apple) TypedRecall)
        assertEqual "Mandarin complete predicates may omit the understood subject: predicates" [] (misclassified chineseIdentification (Just Achieved) ["是苹果","是一个苹果"])
        assertEqual "Mandarin complete predicates may omit the understood subject: fragment" (Just AppropriateAlternative) (classifyAnswer chineseIdentification "苹果")
        forM_ [CloseBy,OverThere] $ \position -> do
            french <- prepare registry French English (EverydayTask (IdentifyItem position Apple) TypedRecall)
            assertEqual "French c’est does not invent a distance contrast" (Just Achieved) (classifyAnswer french "c'est une pomme")
        englishNear <- prepare registry English German (EverydayTask (IdentifyItem CloseBy Apple) TypedRecall)
        assertEqual "unreviewed deixis does not become a checked factual conflict" Nothing (classifyAnswer englishNear "that is an apple")
        forM_ [(CloseBy,Apple,"这是一个苹果","zhè shì yí ge píngguǒ")
              ,(OverThere,TravelTicket,"那是一张车票","nà shì yì zhāng chēpiào")
              ,(OverThere,Apple,"那是一个苹果","nà shì yí ge píngguǒ")
              ,(CloseBy,TravelTicket,"这是一张车票","zhè shì yì zhāng chēpiào")] $ \(position,item,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask (IdentifyItem position item) TypedRecall)
            assertEqual "identification pinyin preserves the model classifier and numeral tone" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
    checkClockTimes registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            forM_ [MorningNine,AfternoonThree] $ \time -> do
                material <- prepare registry target cue (EverydayTask (TellClock time) TypedRecall)
                accepted <- forms (clockForm "ClockAnswers" time)
                short <- forms (clockForm "ClockShort" time)
                other <- forms (clockForm "ClockAnswers" (otherClock time))
                assertEqual "clock replies preserve time and distinguish sentence practice from a short answer: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "clock replies preserve time and distinguish sentence practice from a short answer: short" [] (misclassified material (Just AppropriateAlternative) short)
                assertEqual "clock replies preserve time and distinguish sentence practice from a short answer: conflicting" [] (misclassified material (Just Conflicting) other)
                assertEqual "daypart and sentence requirement are visible before answering: prompt" (clockText time) (partText (materialPrompt material))
                assertEqual "daypart and sentence requirement are visible before answering: context" 1 (length (materialContext material))
                assertEqual "clock labels cannot lose meaningful punctuation" Nothing (classifyAnswer material (T.filter (/= ':') (clockText time)))
        clock <- prepare registry English German (EverydayTask (TellClock AfternoonThree) TypedRecall)
        assertEqual "sentence punctuation preserves the short clock answer" []
            (misclassified clock (Just AppropriateAlternative) ["15:00","15:00."])
        forM_ [(MorningNine,"现在是九点","xiànzài shì jiǔ diǎn"),(AfternoonThree,"现在是三点","xiànzài shì sān diǎn")] $ \(time,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask (TellClock time) TypedRecall)
            assertEqual "clock pinyin matches the complete displayed reply" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
        englishClock <- prepare registry English German (EverydayTask (TellClock AfternoonThree) TypedRecall)
        forM_ ["it is three o'clock in the morning","it was three o'clock","it is 3.0 o'clock","it is -3 o'clock"] $ \answer ->
            assertEqual "unreviewed dayparts, tense and notation cannot receive credit" Nothing (classifyAnswer englishClock answer)
    checkMeetings registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            forM_ [AskMeetingDay,AskMeetingTime,AskMeetingPlace] $ \selected -> do
                material <- prepare registry target cue (EverydayTask selected TypedRecall)
                forM_ (filter (/= selected) [AskMeetingDay,AskMeetingTime,AskMeetingPlace]) $ \other -> do
                    wrong <- forms (modelForm (caseForms other))
                    assertEqual "day, time and place questions cannot substitute for each other"
                        [] (misclassified material (Just Conflicting) wrong)
            let replies = [GiveMeetingDay Monday, GiveMeetingDay Tuesday, GiveMeetingTime MorningNine,
                    GiveMeetingTime AfternoonThree, GiveMeetingPlace Station, GiveMeetingPlace Hotel]
            forM_ replies $ \selected -> do
                material <- prepare registry target cue (EverydayTask selected TypedRecall)
                forM_ (filter (/= selected) replies) $ \other -> do
                    otherMaterial <- prepare registry target cue (EverydayTask other TypedRecall)
                    assertEqual "a reply about another value or field does not answer the requested meeting detail" (Just Conflicting) (classifyAnswer material (partText (materialModel otherMaterial)))
                let shortAndNegative = case selected of
                        GiveMeetingDay day -> (weekdayForm "MeetingDayShort" day,weekdayForm "MeetingDayNegative" day)
                        GiveMeetingTime time -> (clockForm "MeetingTimeShort" time,clockForm "MeetingTimeNegative" time)
                        GiveMeetingPlace place -> (placeForm "MeetingPlaceShort" place,placeForm "MeetingPlaceNegative" place)
                        _ -> error "Expected meeting reply"
                short <- forms (fst shortAndNegative)
                negative <- forms (snd shortAndNegative)
                assertEqual "grammatical short replies miss the sentence instruction; negation changes the plan: short" [] (misclassified material (Just AppropriateAlternative) short)
                assertEqual "grammatical short replies miss the sentence instruction; negation changes the plan: negative" [] (misclassified material (Just Conflicting) negative)
                case selected of
                    GiveMeetingTime time -> do
                        assertEqual "a copied clock label gets sentence feedback without credit: label" (Just AppropriateAlternative) (classifyAnswer material (clockText time))
                        assertEqual "a copied clock label gets sentence feedback without credit: other label" (Just Conflicting) (classifyAnswer material (clockText (otherClock time)))
                        assertEqual "a copied clock label gets sentence feedback without credit: no colon" Nothing (classifyAnswer material (T.filter (/= ':') (clockText time)))
                    _ -> pure ()
                assertEqual "the planned situation and sentence cue precede answering: context" 1 (length (materialContext material))
            timeQuestion <- prepare registry target cue (EverydayTask AskMeetingTime TypedRecall)
            currentTime <- forms "ClockQuestionAnswers"
            assertEqual "asking when a meeting happens is not asking the current time"
                [] (misclassified timeQuestion (Just Conflicting) currentTime)
        forM_ [(English,"we are meeting at 3 o'clock")
              ,(Swedish,"vi ses klockan 15"),(German,"wir treffen uns um drei Uhr")
              ,(Finnish,"me tapaamme kello kolme"),(Czech,"my se sejdeme v 15 hodin")
              ,(French,"nous nous retrouvons à trois heures"),(Mandarin,"三点见面")] $ \(target,answer) -> do
            material <- prepare registry target (if target == English then German else English) (EverydayTask (GiveMeetingTime AfternoonThree) TypedRecall)
            assertEqual "reviewed numeral and subject variants achieve the same planned meeting time" (Just Achieved) (classifyAnswer material answer)
        forM_ [(AskMeetingDay,"我们哪天见面？","Wǒmen nǎ tiān jiànmiàn?")
              ,(AskMeetingTime,"我们几点见面？","Wǒmen jǐ diǎn jiànmiàn?")
              ,(AskMeetingPlace,"我们在哪里见面？","Wǒmen zài nǎlǐ jiànmiàn?")
              ,(GiveMeetingDay Monday,"星期一我们见面","xīngqīyī wǒmen jiànmiàn")
              ,(GiveMeetingDay Tuesday,"星期二我们见面","xīngqī’èr wǒmen jiànmiàn")
              ,(GiveMeetingTime MorningNine,"九点我们见面","jiǔ diǎn wǒmen jiànmiàn")
              ,(GiveMeetingTime AfternoonThree,"三点我们见面","sān diǎn wǒmen jiànmiàn")
              ,(GiveMeetingPlace Station,"我们在火车站见面","wǒmen zài huǒchēzhàn jiànmiàn")
              ,(GiveMeetingPlace Hotel,"我们在旅馆见面","wǒmen zài lǚguǎn jiànmiàn")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "meeting pinyin preserves the displayed sentence's word order and detail" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
        frenchMeeting <- prepare registry French English (EverydayTask (GiveMeetingPlace Hotel) TypedRecall)
        assertEqual "the GF parser fixture is never an accepted learner answer: fixture" Nothing (classifyAnswer frenchMeeting "nous nous retrouvons à hôtel")
        assertEqual "the GF parser fixture is never an accepted learner answer: answer" (Just Achieved) (classifyAnswer frenchMeeting "nous nous retrouvons à l'hôtel")
        englishMeeting <- prepare registry English German (EverydayTask (GiveMeetingTime AfternoonThree) TypedRecall)
        forM_ ["we are meeting at 3.0 o'clock","we are meeting at three o'clock in the morning","we met at three o'clock","let's meet at three o'clock"] $ \answer ->
            assertEqual "unreviewed notation, dayparts, tense and invitations cannot acquire credit" Nothing (classifyAnswer englishMeeting answer)
    checkRoomsAndHelp registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let forms tree = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) tree))
            forM_ [One,Two] $ \nights -> do
                material <- prepare registry target cue (EverydayTask (RequestRoom nights) TypedRecall)
                accepted <- forms (roomForm "RoomAnswers" nights)
                wrong <- concat <$> traverse (forms . roomForm "RoomAnswers") (filter (/= nights) [One,Two,Three])
                assertEqual "room requests preserve duration and accept reviewed short or polite requests: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "room requests preserve duration and accept reviewed short or polite requests: conflicting" [] (misclassified material (Just Conflicting) wrong)
            help <- prepare registry target cue (EverydayTask RequestHelp TypedRecall)
            requests <- forms "HelpAnswers"
            offers <- forms "HelpOffer"
            assertEqual "ordinary help accepts reviewed address forms and imperatives but preserves the participant roles: requests" [] (misclassified help (Just Achieved) requests)
            assertEqual "ordinary help accepts reviewed address forms and imperatives but preserves the participant roles: offers" [] (misclassified help (Just Conflicting) offers)
        forM_ [(RequestRoom One,"我想要一间房间，住一晚","wǒ xiǎng yào yì jiān fángjiān, zhù yì wǎn")
              ,(RequestRoom Two,"我想要一间房间，住两晚","wǒ xiǎng yào yì jiān fángjiān, zhù liǎng wǎn")
              ,(RequestHelp,"你能帮我吗？","Nǐ néng bāng wǒ ma?")] $ \(selected,han,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "practical pinyin matches room count, duration and help roles" (Uttered (Utterance Mandarin han (Just pinyin))) (materialModel material)
        englishRoom <- prepare registry English German (EverydayTask (RequestRoom Two) TypedRecall)
        forM_ ["one room for 2.0 nights please","one room for -2 nights please","two rooms for two nights please","one room for two people please","I booked a room for two nights"] $ \answer ->
            assertEqual "unreviewed numeric notation, room count, occupancy and completed bookings cannot receive credit" Nothing (classifyAnswer englishRoom answer)
    checkNumericSpacing _ = do
        forM_ [NumericWords,NumericHan] $ \policy -> do
            forM_ [(".5","5"),("1.2","12"),("1,2","12"),("1:2","12"),("1 2","12"),("1-2","12"),("1/2","12")
                  ,("1","-1"),("1","10"),("1 euro","1 cent"),("09:00","0900"),("9:00","15:00")
                  ,("一 二","一二"),("一，二","一二")] $ \(leftValue,rightValue) ->
                assertBool ("numeric normalization retains quantities, units and time separators: " <> show (leftValue,rightValue))
                    (normalizeAnswer policy leftValue /= normalizeAnswer policy rightValue)
        let spacedDigits = normalizeAnswer NumericHan "请给我 1 2 个苹果"
        assertEqual "Han spaces cannot join separate numbers, but can surround classifiers: separate numbers" "请给我1 2个苹果" spacedDigits
        assertEqual "Han spaces cannot join separate numbers, but can surround classifiers: classifiers" "请给我2个苹果" (normalizeAnswer NumericHan "请 给我 2 个 苹果！")
    checkPreferences registry = do
        chineseNegative <- prepare registry Mandarin English (EverydayTask (ReplyAvailability Unavailable Tea) TypedRecall)
        assertEqual "Mandarin availability uses mei with matching pinyin and a visible question: model" (Uttered (Utterance Mandarin "没有茶" (Just "méi yǒu chá"))) (materialModel chineseNegative)
        assertEqual "Mandarin availability uses mei with matching pinyin and a visible question: context" [Uttered (Utterance Mandarin "有茶吗？" (Just "Yǒu chá ma?"))] (materialContext chineseNegative)
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let preference p drink = EverydayTask (ExpressPreference p drink) TypedRecall
                targetForms expression = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) expression))
            forM_ [Likes,DoesNotLike] $ \p -> do
                material <- prepare registry target cue (preference p Coffee)
                accepted <- targetForms (preferenceForm "PreferenceAnswers" p Coffee)
                wrongPolarity <- targetForms (preferenceForm "PreferenceAnswers" (oppositePreference p) Coffee)
                wrongDrink <- targetForms (preferenceForm "PreferenceAnswers" p Tea)
                assertEqual "all reviewed preference agreement forms achieve" [] (misclassified material (Just Achieved) accepted)
                assertEqual "preference contrasts preserve polarity and drink" [] (misclassified material (Just Conflicting) (wrongPolarity <> wrongDrink))
            bill <- prepare registry target cue (EverydayTask RequestBill TypedRecall)
            brief <- targetForms "BriefBill"
            wrongRequest <- targetForms (servingForm "Request" (Serving Cup Coffee))
            assertEqual "brief bill requests achieve without mandatory politeness" [] (misclassified bill (Just Achieved) brief)
            assertEqual "requesting another drink does not request the bill" [] (misclassified bill (Just Conflicting) wrongRequest)
        czechPreference <- prepare registry Czech English (EverydayTask (ExpressPreference Likes Coffee) TypedRecall)
        assertEqual "Czech model is explicit and both speaker forms are taught without a gender requirement: model" "mám rád kávu" (partText (materialModel czechPreference))
        assertEqual "Czech model is explicit and both speaker forms are taught without a gender requirement: accepted" [] (misclassified czechPreference (Just Achieved) ["mám rád kávu","mám ráda kávu","já mám rád kávu","já mám ráda kávu"])
        assertBool "Czech model is explicit and both speaker forms are taught without a gender requirement: model help" ("ráda" `T.isInfixOf` foldMap id (materialModelHelp czechPreference))
        assertEqual "Czech model is explicit and both speaker forms are taught without a gender requirement: help" Nothing (materialHelp czechPreference)
        finnishPreference <- prepare registry Finnish English (EverydayTask (ExpressPreference Likes Coffee) TypedRecall)
        assertEqual "Finnish canonical selection is independent of sorted answer variants: model" "pidän kahvista" (partText (materialModel finnishPreference))
        assertEqual "Finnish canonical selection is independent of sorted answer variants: accepted" [] (misclassified finnishPreference (Just Achieved) ["pidän kahvista","minä pidän kahvista"])
        chinesePreference <- prepare registry Mandarin English (EverydayTask (ExpressPreference DoesNotLike Coffee) TypedRecall)
        assertEqual "preference pinyin follows the complete canonical model" (Uttered (Utterance Mandarin "我不喜欢咖啡" (Just "wǒ bù xǐhuan kāfēi"))) (materialModel chinesePreference)
        chineseBill <- prepare registry Mandarin English (EverydayTask RequestBill TypedRecall)
        assertEqual "bill request has its own matching pinyin" (Uttered (Utterance Mandarin "请结账" (Just "qǐng jiézhàng"))) (materialModel chineseBill)
    checkNamesAndRepairs registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            question <- prepare registry target cue (EverydayTask AskName TypedRecall)
            questionVariants <- right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) "NameQuestionAnswers"))
            assertEqual "reviewed name-question address variants achieve" [] (misclassified question (Just Achieved) questionVariants)
            forM_ [Lina,Omar] $ \name -> do
                reply <- prepare registry target cue (EverydayTask (GiveName name) TypedRecall)
                short <- right (preparedSurface registry (GrammarRequest EverydayGrammar (Natural target) (nameForm "NameLabel" name)))
                wrong <- right (preparedSurface registry (GrammarRequest EverydayGrammar (Natural target) (nameForm "NameLabel" (otherName name))))
                full <- right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) (nameForm "NameReplyAnswers" name)))
                assertEqual "names remain anchored to the displayed question and fictional speaker: context" [materialModel question] (materialContext reply)
                assertEqual "names remain anchored to the displayed question and fictional speaker: short" (Just AppropriateAlternative) (classifyAnswer reply short)
                assertEqual "names remain anchored to the displayed question and fictional speaker: wrong name" (Just Conflicting) (classifyAnswer reply wrong)
                assertEqual "names remain anchored to the displayed question and fictional speaker: full" [] (misclassified reply (Just Achieved) full)
                assertEqual "names remain anchored to the displayed question and fictional speaker: question" (Just Conflicting) (classifyAnswer reply (partText (materialModel question)))
            forM_ [(AskToRepeat,"RepeatSpeech","SlowerSpeech"),(AskToSlowDown,"SlowerSpeech","RepeatSpeech")] $ \(selected,intended,other) -> do
                material <- prepare registry target cue (EverydayTask selected TypedRecall)
                accepted <- right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) ("RepairAnswers " <> intended)))
                conflicting <- right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) ("RepairAnswers " <> other)))
                assertEqual "repair variants preserve the distinction between repetition and speaking pace: accepted" [] (misclassified material (Just Achieved) accepted)
                assertEqual "repair variants preserve the distinction between repetition and speaking pace: conflicting" [] (misclassified material (Just Conflicting) conflicting)
        chineseName <- prepare registry Mandarin English (EverydayTask (GiveName Omar) TypedRecall)
        assertEqual "the translated fictional name has complete-utterance pinyin" (Uttered (Utterance Mandarin "我叫奥马尔" (Just "wǒ jiào Àomǎ'ěr"))) (materialModel chineseName)
        chineseSlower <- prepare registry Mandarin English (EverydayTask AskToSlowDown TypedRecall)
        assertEqual "slower speech uses a manner complement and matching pinyin" (Uttered (Utterance Mandarin "请说得慢一点" (Just "qǐng shuō de màn yìdiǎn"))) (materialModel chineseSlower)
    checkIntroductions registry = do
        forM_ languages $ \target -> forM_ (filter (/= target) languages) $ \cue -> do
            let targetForms expression = right (preparedReferences registry (GrammarRequest EverydayGrammar (Natural target) expression))
                checked material classification expression = do
                    forms <- targetForms expression
                    assertBool "personal facts retain their assessment across all cue languages: forms exist" (not (null forms))
                    assertEqual "personal facts retain their assessment across all cue languages" [] (misclassified material (Just classification) forms)
            origin <- prepare registry target cue (EverydayTask AskOrigin TypedRecall)
            residence <- prepare registry target cue (EverydayTask AskResidence TypedRecall)
            forM_ [(origin,"OriginQuestionAnswers","ResidenceQuestionAnswers"),(residence,"ResidenceQuestionAnswers","OriginQuestionAnswers")] $ \(material,equivalents,conflict) -> do
                checked material Achieved equivalents
                checked material Conflicting conflict
            forM_ [(GiveOrigin Finland,origin,"Origin","Finland","Germany","CountryResidence")
                  ,(GiveOrigin Germany,origin,"Origin","Germany","Finland","CountryResidence")
                  ,(GiveResidence Helsinki,residence,"Residence","Helsinki","Berlin","CityOrigin")
                  ,(GiveResidence Berlin,residence,"Residence","Berlin","Helsinki","CityOrigin")] $ \(selected,question,projection,place,other,wrongMeaning) -> do
                reply <- prepare registry target cue (EverydayTask selected TypedRecall)
                checked reply Achieved (projection <> "Answers " <> place)
                checked reply AppropriateAlternative (projection <> "Short " <> place)
                checked reply Conflicting (projection <> "Answers " <> other)
                checked reply Conflicting (projection <> "Short " <> other)
                checked reply Conflicting (wrongMeaning <> " " <> place)
                assertEqual "reply context asks the intended field and form feedback is localized: context" [materialModel question] (materialContext reply)
                assertBool "reply context asks the intended field and form feedback is localized: feedback" (maybe False (not . T.null) (Map.lookup (classificationText AppropriateAlternative) (feedbackByCode reply)))
        forM_ [(Czech,GiveOrigin Finland,"jsem z Finska","já jsem z Finska","z Finska","Finsko")
              ,(Czech,GiveResidence Helsinki,"bydlím v Helsinkách","já bydlím v Helsinkách","v Helsinkách","Helsinky")
              ,(Finnish,GiveOrigin Finland,"olen Suomesta","minä olen Suomesta","Suomesta","Suomi")
              ,(Finnish,GiveResidence Helsinki,"asun Helsingissä","minä asun Helsingissä","Helsingissä","Helsinki")] $ \(target,selected,model,full,short,label) -> do
            material <- prepare registry target English (EverydayTask selected TypedRecall)
            assertEqual "pronoun omission is a complete clause; contextual fragments keep their inflection: model" model (partText (materialModel material))
            assertEqual "pronoun omission is a complete clause; contextual fragments keep their inflection: full" (Just Achieved) (classifyAnswer material full)
            assertEqual "pronoun omission is a complete clause; contextual fragments keep their inflection: short" (Just AppropriateAlternative) (classifyAnswer material short)
            assertEqual "pronoun omission is a complete clause; contextual fragments keep their inflection: label" Nothing (classifyAnswer material label)
        forM_ [(AskOrigin,"你来自哪个国家？","Nǐ láizì nǎ ge guójiā?")
              ,(AskResidence,"你住在哪个城市？","Nǐ zhù zài nǎ ge chéngshì?")
              ,(GiveOrigin Finland,"我来自芬兰","wǒ láizì Fēnlán")
              ,(GiveOrigin Germany,"我来自德国","wǒ láizì Déguó")
              ,(GiveResidence Helsinki,"我住在赫尔辛基","wǒ zhù zài Hè'ěrxīnjī")
              ,(GiveResidence Berlin,"我住在柏林","wǒ zhù zài Bólín")] $ \(selected,script,pinyin) -> do
            material <- prepare registry Mandarin English (EverydayTask selected TypedRecall)
            assertEqual "personal-place pinyin matches the complete canonical utterance and word order" (Uttered (Utterance Mandarin script (Just pinyin))) (materialModel material)
    checkServingsAndAnswerPolicies registry = do
        let serving = Serving Glass Water
            waterCase = RequestDrink serving
            waterTask = EverydayTask waterCase TypedRecall
            requestsPinyin selected expression =
                Set.member (GrammarRequest EverydayGrammar MandarinPinyin expression) (everydayRequests English [Mandarin] selected)
        finnishModel <- prepare registry Finnish English waterTask
        finnishCue <- prepare registry English Finnish waterTask
        assertBool "the Finnish drink request is a question" (T.isSuffixOf "?" (partText (materialModel finnishModel)))
        label <- right (preparedSurface registry (GrammarRequest EverydayGrammar (Natural Finnish) (servingForm "ServingName" serving)))
        assertEqual "the Finnish serving label uses its plain spoken form" (Uttered (Utterance Finnish label Nothing)) (materialPrompt finnishCue)
        let clockCase = TellClock MorningNine
        clockCue <- prepare registry English Mandarin (EverydayTask clockCase TypedRecall)
        assertEqual "the Mandarin clock cue uses prose and requests only the natural clock label: prose" (Prose (clockText MorningNine)) (materialPrompt clockCue)
        assertBool "the Mandarin clock cue uses prose and requests only the natural clock label: no pinyin" (not (requestsPinyin clockCase (clockForm "ClockLabel" MorningNine)))
        water <- prepare registry English German waterTask
        assertEqual "natural brief and punctuated requests achieve" [] (misclassified water (Just Achieved)
            ["a glass of water","A glass of water, please!"])
        assertEqual "wrong drink and explicit wrong container conflict" [] (misclassified water (Just Conflicting)
            ["a glass of tea please","a cup of water please"])
        mandarinWater <- prepare registry Mandarin English waterTask
        assertEqual "Mandarin pinyin belongs to the complete displayed request" (Uttered (Utterance Mandarin "请给我一杯水，用玻璃杯" (Just "qǐng gěi wǒ yì bēi shuǐ, yòng bōlibēi"))) (materialModel mandarinWater)
        assertEqual "ambiguous Mandarin container is not marked conflicting" Nothing (classifyAnswer mandarinWater "请给我一杯水")
        assertEqual "explicit Mandarin vessels distinguish requests: tea cup" (Just Conflicting) (classifyAnswer mandarinWater "请给我一杯水，用茶杯")
        assertEqual "explicit Mandarin vessels distinguish requests: glass" (Just Achieved) (classifyAnswer mandarinWater "一杯水，用玻璃杯。")
        mandarinCue <- prepare registry English Mandarin waterTask
        assertBool "the Mandarin serving label requests and displays its own reading: requested"
            (requestsPinyin waterCase (servingForm "ServingName" serving))
        assertEqual "the Mandarin serving label requests and displays its own reading: displayed" (Uttered (Utterance Mandarin "一杯水，用玻璃杯" (Just "yì bēi shuǐ, yòng bōlibēi"))) (materialPrompt mandarinCue)
        assertEqual "Mandarin cue makes the required vessel visible: prompt" "一杯水，用玻璃杯" (partText (materialPrompt mandarinCue))
        assertEqual "Mandarin cue makes the required vessel visible: wrong vessel" (Just Conflicting) (classifyAnswer mandarinCue "a cup of water please")
        let feedback = Map.fromList [(Achieved,Acknowledgement German),(Conflicting,AuthoredFeedback "Andere Bestellung.")]
        void (left (answerPolicy PhraseWords [("Please!",Achieved),("please",Conflicting)] feedback))
        assertEqual "lexical accents and apostrophes survive normalization: accents" "thé s'il vous plaît" (normalizeAnswer PhraseWords "THÉ, s’il vous plaît!")
        assertBool "lexical accents and apostrophes survive normalization: distinct words" (normalizeAnswer PhraseWords "thé" /= normalizeAnswer PhraseWords "the")
        emptyPolicy <- right (answerPolicy PhraseWords [] Map.empty)
        void (left (validateContrasts [water,water{materialHelp=Just "hidden",materialPolicy=emptyPolicy}]))
        void (left (recipeCases (EverydayCases [waterCase] Study))) -- study recipes cannot enter review
    checkShortResponses registry = do
        english <- prepare registry English German (ResponseTask (ContextualReply Affirmative) (ResponseCase Possession "book_N") TypedRecall)
        assertEqual "a punctuated negative reply still conflicts" (Just Conflicting) (classifyAnswer english "No!")
        assertBool "punctuation inside a short Han reply is significant"
            (normalizeAnswer HanResponse "没。有" /= normalizeAnswer HanResponse "没有")
        forM_ [(possession,"你有书吗？","有","我有书","我没有书"),(membership,"你是学生吗？","是","我是学生","我不是学生"),(property,"你累吗？","很累","我很累","我不累")]
            $ \(task,question,echo,full,negative) -> do
                material <- prepare registry Mandarin English task
                assertEqual "question is derived from case" question (partText (materialPrompt material))
                assertEqual "requested short reply achieves" (Just Achieved) (classifyAnswer material echo)
                assertEqual "full reply misses echo without being ungrammatical" (Just AppropriateAlternative) (classifyAnswer material full)
                assertEqual "negative reply conflicts" (Just Conflicting) (classifyAnswer material negative)
                assertEqual "unreviewed yes is unknown" Nothing (classifyAnswer material "对")
                case materialPrompt material of
                    Uttered u -> assertBool "pronunciation belongs to question" (utterancePronunciation u /= Nothing)
                    other -> assertFailure ("pronunciation belongs to question, got " <> show other)
        apple <- prepare registry Mandarin English heldOut
        cold <- prepare registry Mandarin English contrast
        assertEqual "held-out argument changes question" "你有苹果吗？" (partText (materialPrompt apple))
        assertEqual "question typography covers translation and pinyin: translation" [Uttered (Utterance English "Do you have an apple?" Nothing)] (materialContext apple)
        case materialPrompt apple of
            Uttered u -> assertEqual "question typography covers translation and pinyin: pinyin" (Just "Nǐ yǒu píngguǒ ma?") (utterancePronunciation u)
            other -> assertFailure ("question typography covers translation and pinyin, got " <> show other)
        assertEqual "contrast changes answer: cold" (Just Achieved) (classifyAnswer cold "很冷")
        assertEqual "contrast changes answer: tired" Nothing (classifyAnswer cold "很累")
        assertEqual "bare adjective is appropriate but misses requested hen pattern" (Just AppropriateAlternative) (classifyAnswer cold "冷")
        void (left (validateContrasts [apple,cold{materialPrompt=materialPrompt apple,materialInstruction=materialInstruction apple,materialContext=materialContext apple}])) -- hidden assessment contrast fails
        let feedback = Map.fromList [(Achieved,Acknowledgement English),(Conflicting,AuthoredFeedback "Opposite reply.")]
        void (left (answerPolicy FoldedWords [("Yes",Achieved),(" yes ",Conflicting)] feedback))
        forM_ [Map.empty, Map.singleton Achieved (AuthoredFeedback " ")] $ \invalid ->
            assertEqual "classified answers need localized feedback" (Left "Missing localized outcome feedback for achieved")
                (answerPolicy FoldedWords [("yes",Achieved)] invalid)
    checkFormOfAddress registry = do
        english <- prepare registry French English address
        german <- prepare registry French German address
        assertEqual "cue does not change target" (materialModel german) (materialModel english)
        assertEqual "English needs convention and number" 2 (length (materialContext english))
        assertEqual "German respectful cue still needs number" 1 (length (materialContext german))
        let cues = [English,German]
        pluralRegistry <- resolveRequests registry (Set.unions [communicationRequests French cues (plural convention) | convention <- [Familiar,Respectful]]) >>= right
        forM_ cues $ \cue -> do
            familiar <- prepare pluralRegistry French cue (plural Familiar)
            respectful <- prepare pluralRegistry French cue (plural Respectful)
            assertEqual "French plural form does not distinguish convention: model" "Vous venez\x202f?" (partText (materialModel familiar))
            assertEqual "French plural form does not distinguish convention: conventions" (materialModel familiar) (materialModel respectful)
            assertBool "plural explanation does not teach singular tu" (not ("tu" `elem` T.words (foldMap id (materialModelHelp familiar))))
            assertEqual "plural explanation describes the common form under both conventions: conventions" (materialModelHelp familiar) (materialModelHelp respectful)
            assertBool "plural explanation describes the common form under both conventions: vous" ("vous" `T.isInfixOf` foldMap id (materialModelHelp familiar))
        void (left (validateCommunication English address english{materialContext=[]})) -- missing required English convention fails
        recognize <- prepare registry French English recognition
        assertEqual "recognition reveals number only" [Prose "You are addressing one person."] (materialContext recognize)
        void (left (validateCommunication English recognition recognize{materialHelp=Just "Respectful"})) -- recognition leak fails
    checkReviewSelection registry = do
        simple <- prepare registry German English compact
        assertEqual "reply retains its question and translated context: context" [Uttered (Utterance English "Do you have a book?" Nothing)] (materialContext simple)
        assertEqual "reply retains its question and translated context: prompt" "Hast du ein Buch?" (partText (materialPrompt simple))
        assertEqual "reply retains its question and translated context: model" "ja" (partText (materialModel simple))
        let book = lexical "book_N"; appleId = lexical "apple_N"; selected = Just (Set.singleton book)
        assertBool "all variable teaching slots must match: selected slot" (slotsAllowed selected [book])
        assertBool "all variable teaching slots must match: unselected slot" (not (slotsAllowed selected [book,appleId]))
        assertBool "slotless compact card excluded from word filter" (not (slotsAllowed selected []))
        candidates <- right (recipeCases (ResponseCases ShortEcho Possession ["book_N","apple_N"] TypedRecall))
        assertBool "unintroduced selection has no case" (not (any (caseEligible (Set.singleton book) (Just (Set.singleton appleId))) candidates))
    prepare registry target cue task = right (prepareCommunication registry Map.empty target [cue] task >>= maybe (Left "Missing cue") Right . Map.lookup cue)
    misclassified :: Material -> Maybe Classification -> [Text] -> [(Text,Maybe Classification)]
    misclassified material expected forms = [(form,actual) | form <- forms, let actual = classifyAnswer material form, actual /= expected]
