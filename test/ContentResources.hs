module ContentResources (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import TestSupport (right)
import Test.Tasty.HUnit ((@?=))
import Control.Monad (forM_, void)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Palaver.Content.Compile
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Curriculum (courses)
import Palaver.Content.Curriculum.Everyday (withEveryday)
import Palaver.Content.Curriculum.Phrasebook qualified as Phrasebook
import Palaver.Content.Load
import Palaver.Content.Vocabulary
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Task (PreparedTask (PreparedCommunication))
import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language (..), languageTag, selectorLanguages, parseLanguage)
import Palaver.GF.Grammar
import Palaver.GF.Resources
import Palaver.Learning.Plan (guidedPlan)
import Palaver.Learning.Types (LearnerFacts (..), PlannedActivity (AuthoredStep), entryActivity)

tests :: IO LoadedContent -> TestTree
tests published = testGroup "content resources"
    [ testCase "language tags and missing artifacts" missingArtifacts
    , testCase "native, projected and unsupported profiles" (published >>= checkProfiles . loadedRegistry)
    , testCase "vocabulary and contextual phrase material" (published >>= checkVocabulary)
    , testCase "expressions and profiles belong to their grammar" (published >>= checkGrammar . loadedRegistry)
    , testCase "curriculum builders preserve unit checks" (published >>= checkContributedUnit . loadedRegistry)
    , testCase "invalid lesson and unit-check declarations" (published >>= checkAuthoring . loadedRegistry)
    , testCase "restricted courses load only declared resources" checkRestricted
    ]

missingArtifacts :: IO ()
missingArtifacts = do
    paths <- loadGrammarPaths
    map languageTag selectorLanguages @?= ["en","sv","de","fi","cs","cmn-Hans","fr"]
    forM_ selectorLanguages $ \language -> parseLanguage (languageTag language) @?= Just language
    parseLanguage "en-x-il" @?= Nothing
    let wrongLexicon = grammarPath paths AddressGrammar
    loadRegistry (overrideGrammarPath LearningGrammar wrongLexicon paths) (Set.singleton LearningGrammar)
        >>= expectError ("learning (" <> T.pack wrongLexicon <> "): Unknown concrete: PalaverLexiconEng")
    let missingResponsePath = overrideGrammarPath ResponseGrammar "/missing/response.pgf" paths
    missing <- loadContent missingResponsePath
    assertBool "the catalog identifies the response artifact dependency" $ case missing of
        Left err -> "response" `T.isInfixOf` err && "/missing/response.pgf" `T.isInfixOf` err
        Right _ -> False
    missingStory <- loadContent (overrideGrammarPath StoryGrammar "/missing/stories.pgf" paths)
    assertBool "published story dependency fails clearly before learner state initialization" $ case missingStory of
        Left err -> "stories" `T.isInfixOf` err && "/missing/stories.pgf" `T.isInfixOf` err
        Right _ -> False
    let missingEverydayPath = overrideGrammarPath EverydayGrammar "/missing/everyday.pgf" paths
    missingCafe <- loadContent missingEverydayPath
    assertBool "the catalog requires the cafe grammar" $ case missingCafe of
        Left err -> "everyday" `T.isInfixOf` err && "/missing/everyday.pgf" `T.isInfixOf` err
        Right _ -> False

checkProfiles :: Registry -> IO ()
checkProfiles publishedRegistry = do
    projected <- right (registryProfile publishedRegistry LearningGrammar MandarinPinyin)
    native <- right (registryProfile publishedRegistry LearningGrammar (Natural Mandarin))
    (profileName projected,profileRole projected,profileCodec projected) @?=
        ("PalaverLexiconCmnPinyin",Pronunciation,SpacedText)
    (profileName native,profileRole native,profileCodec native) @?=
        ("PalaverLexiconCmnHans",NaturalText,HanCharacters)
    assertEqual "address grammar has no Swedish presentation" (Left "Missing profile: address/sv")
        (void (registryProfile publishedRegistry AddressGrammar (Natural Swedish)))

checkVocabulary :: LoadedContent -> IO ()
checkVocabulary content = do
    forM_ [("a1-de",[("fox_N","der Fuchs"),("dog_N","der Hund"),("cat_N","die Katze"),("car_N","das Auto"),("house_N","das Haus"),("book_N","das Buch"),("apple_N","der Apfel")])
          ,("a1-sv",[("house_N","ett hus"),("cat_N","en katt")])] $ \(courseKey,forms) -> do
        course <- right (maybe (Left courseKey) Right (Map.lookup courseKey (loadedCourses content)))
        forM_ forms $ \(symbol,expected) -> do
            item <- right (maybe (Left symbol) Right (Map.lookup (lexical symbol) (courseVocabulary course)))
            assertEqual "study display teaches the article before testing gender" expected (itemStudyForm item)
    let everydayWords = map NamedItem
            ["water","tea","coffee","finland","germany","helsinki","berlin"
            ,"finnish-language","german-language","english-language","university-student","teacher"
            ,"reading","walking","railway-station","hotel","toilets","bus","train","travel-ticket","monday","tuesday"]
        everydayPhrases = [("ask-name","ask-name"),("ask-to-repeat","request-repetition")
            ,("ask-to-slow-down","request-slower-speech"),("ask-for-bill","request-bill")
            ,("ask-time","ask-clock"),("ask-for-help","request-help")]
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        forM_ everydayWords $ \ref -> do
            item <- right (maybe (Left (vocabKey ref)) Right (Map.lookup ref (courseVocabulary course)))
            assertBool "everyday words have all supported cue presentations" (all (`Map.member` itemReferences item) (courseCues course))
        forM_ (Map.elems (courseVocabulary course)) $ \item ->
            assertBool ("unexpected pronunciation for " <> show (courseId course,itemId item)) $
                if courseTargetTag course == "cmn-Hans" then maybe False (not . T.null) (itemPronunciation item)
                else itemPronunciation item == Nothing
        assertBool "the apple has one shared identity across shopping and optional noun lessons"
            (Map.member (lexical "apple_N") (courseVocabulary course)
                && not (Map.member (NamedItem "apple") (courseVocabulary course)))
        university <- right (maybe (Left ("university-student" :: T.Text)) Right (Map.lookup (NamedItem "university-student") (courseVocabulary course)))
        assertBool "usage cues are omitted where the translation already states the university sense"
            (not (Map.member English (itemIntent university)) && not (Map.member Mandarin (itemIntent university)))
        assertBool "usage cues clarify the student sense in the ambiguous cue languages"
            (all (`Map.member` itemIntent university) (filter (/= courseTarget course) [German,French]))
        forM_ everydayPhrases $ \(key,family) -> do
            let ref = NamedItem key
                linked = [(item,prepared) | lesson <- allLessons course,(sid,item,_) <- lessonPhraseIntroductions lesson
                    ,Just prepared <- [Map.lookup (lessonId lesson,sid) (courseTasks course)]]
            item <- right (maybe (Left key) Right (Map.lookup ref (courseVocabulary course)))
            assertBool "a fixed expression has one shared communicative memory, not a duplicate meaning card"
                (Map.notMember (MeaningRecall ref) (courseReviews course)
                    && case Map.lookup (ConstructionRecall (ReviewFamilyId family)) (courseReviews course) of
                        Just ConstructionReview{constructionPhrase=Just word} -> word == ref
                        _ -> False)
            case lookup ref linked of
                Just (PreparedCommunication _ presentations) -> forM_ (Map.toList presentations) $ \(cue,material) ->
                    case (materialPrompt material,materialModel material) of
                        (Uttered prompt,Uttered model) -> do
                            assertEqual "vocabulary preserves contextual phrase meaning, punctuation and pronunciation in every cue (reference)" (Right (utteranceText prompt)) (referenceFor cue item)
                            assertEqual "vocabulary preserves contextual phrase meaning, punctuation and pronunciation in every cue (study form)" (utteranceText model) (itemStudyForm item)
                            assertEqual "vocabulary preserves contextual phrase meaning, punctuation and pronunciation in every cue (pronunciation)" (utterancePronunciation model) (itemPronunciation item)
                        _ -> fail "A fixed phrase must have self-contained utterances"
                _ -> fail "A fixed phrase is missing its contextual teaching"
    forM_ [("a1-fi","finland","Suomi"),("a1-fi","reading","lukeminen")
          ,("a1-fi","bus","bussi"),("a1-cs","german-language","němčina")
          ,("a1-de","water","das Wasser"),("a1-de","bus","der Bus"),("a1-de","teacher","der Lehrer")
          ,("a1-fr","walking","se promener"),("a1-sv","teacher","en lärare")
          ,("mandarin-writing","water","水")] $ \(courseKey,key,form) -> do
        course <- right (maybe (Left courseKey) Right (Map.lookup courseKey (loadedCourses content)))
        item <- right (maybe (Left key) Right (Map.lookup (NamedItem key) (courseVocabulary course)))
        assertEqual "vocabulary uses a citation form rather than a governed short reply" form (itemStudyForm item)

checkGrammar :: Registry -> IO ()
checkGrammar registry = do
    response <- right (registryGrammar registry ResponseGrammar)
    address <- right (registryGrammar registry AddressGrammar)
    utterance <- right (checkExpression response "Ask (Possession book_N)")
    responseProfile <- right (registryProfile registry ResponseGrammar (Natural English))
    addressProfile <- right (registryProfile registry AddressGrammar (Natural English))
    wrongGrammar <- referenceForms address responseProfile utterance
    wrongProfile <- referenceForms response addressProfile utterance
    let mismatch = Left "GF expression/profile belongs to another grammar"
    assertEqual "expression must match the loaded grammar" mismatch wrongGrammar
    assertEqual "profile must match the expression's grammar" mismatch wrongProfile

checkContributedUnit :: Registry -> IO ()
checkContributedUnit registry = do
    let base = Phrasebook.english
        opening = NE.head (sourceUnits base)
        greeting = lexical "Greeting_Phrase"
        lesson = lessonSource CourseLesson "fixture-greeting" (unitTitle opening) (("greet", Introduce greeting) :| [])
        unit = UnitSource "fixture-unit" (unitTitle opening) (unitGoal opening) (lesson :| [])
        check = (unitId unit, (lessonId lesson, PhraseTask greeting TypedRecall) :| [])
        source = base{sourceUnits=sourceUnits base <> (unit :| []), sourceUnitChecks=sourceUnitChecks base <> [check]}
    course <- compileCourse registry (withEveryday source) >>= right
    forM_ [unitId unit, unitId opening, "cafe"] $ \key ->
        assertBool ("Missing unit check " <> show key) (Map.member key (courseUnitChecks course))

checkAuthoring :: Registry -> IO ()
checkAuthoring registry = do
    base <- case courses of c:_ -> pure c; [] -> fail "Missing fixture course"
    let changeLessons f source = source{sourceUnits=fmap (\unit -> unit{unitLessons=fmap f (unitLessons unit)}) (sourceUnits source)}
        rejectedCourse message source = compileCourse registry source >>= expectError message
        publishedCourse key = maybe (fail ("Missing fixture course " <> show key)) pure (find ((== key) . sourceId) courses)
    forM_ ["sv-x-gloss-en","cmn-Latn-pinyin"] $ \tag -> parseLanguage tag @?= Nothing
    let goalWith rows = base{sourceGoal=localized rows}
        missingGoal = goalWith ((German,"Ziel") :| [])
        duplicateGoal = goalWith ((English,"one") :| [(English,"two")])
        blankGoal = goalWith ((English,"  ") :| [])
        goalError reason = unCourseId (sourceId base) <> ": goal: " <> reason <> " translation in en"
    forM_ [("missing",missingGoal),("duplicate",duplicateGoal),("blank",blankGoal)] $ \(reason,source) -> do
        result <- compileCourse registry source
        either Just (const Nothing) result @?= Just (goalError reason)
    (compileTranslation OptionalUsage "usage" (localized ((English,"") :| [])) >>= ($ English)) @?= Right ""
    rejectedCourse "Course has no main lessons" (changeLessons (\lesson -> lesson{lessonTrack=ExtraLesson}) base)
    rejectedCourse "Main lesson lacks a course cue" (changeLessons (\lesson ->
        if lessonId lesson == "first-contact" then lesson{lessonCues=OnlyCues (English :| [])} else lesson) base)
    rejectedCourse "Missing prerequisite objective" (changeLessons (\lesson ->
        if lessonId lesson == "first-contact" then lesson{lessonRequires=["not-taught"]} else lesson) base)
    rejectedCourse "Lesson note needs a study example" (changeLessons (\lesson ->
        if lessonId lesson == "cafe-preferences" then lesson{lessonHelp=[entry{helpSteps=["likes-coffee-typed-recall"]} | entry <- lessonHelp lesson]} else lesson) base)
    let changeCafeCheck change source = source{sourceUnitChecks=
            [(key,if key == "cafe" then change steps else steps) | (key,steps) <- sourceUnitChecks source]}
        withoutNegativeTea steps = case filter (/= ("cafe-preferences",EverydayTask (ExpressPreference DoesNotLike Tea) TypedRecall)) (NE.toList steps) of
            first:rest -> first :| rest
            [] -> error "Empty cafe fixture"
        swapQuestions (lid,task)
            | lid == "cafe-availability" && task == EverydayTask (AskAvailability Coffee) TypedRecall = (lid,EverydayTask (ReplyAvailability Available Coffee) TypedRecall)
            | lid == "cafe-availability" && task == EverydayTask (ReplyAvailability Available Coffee) TypedRecall = (lid,EverydayTask (AskAvailability Coffee) TypedRecall)
            | otherwise = (lid,task)
        studyInstead (sid,Task (Communication (EverydayTask selected _)))
            | sid == "does-not-like-tea-typed-recall" = (sid,Task (Communication (EverydayTask selected Study)))
        studyInstead other = other
    rejectedCourse "Duplicate unit check" (base{sourceUnitChecks=sourceUnitChecks base <> take 1 (sourceUnitChecks base)})
    rejectedCourse "Duplicate unit check exercise" (changeCafeCheck (\steps -> NE.head steps NE.<| steps) base)
    rejectedCourse "outside its main lessons" (changeCafeCheck (\steps -> ("name-exchange",EverydayTask AskName TypedRecall) NE.<| steps) base)
    rejectedCourse "requires a typed communication exercise" (changeCafeCheck (\steps -> ("cafe-bill",EverydayTask RequestBill Study) NE.<| steps) base)
    rejectedCourse "omits a taught meaning" (changeCafeCheck withoutNegativeTea base)
    rejectedCourse "omits a taught meaning" (changeCafeCheck withoutNegativeTea (changeLessons (\lesson ->
        if lessonId lesson == "cafe-preferences" then lesson{lessonSteps=fmap studyInstead (lessonSteps lesson)} else lesson) base))
    rejectedCourse "reveals an answer in dialogue context" (changeCafeCheck (fmap swapQuestions) base)
    let opening = unitId (NE.head (sourceUnits base))
        changeOpening change = base{sourceUnitChecks=[(key,if key == opening then change entries else entries) | (key,entries) <- sourceUnitChecks base]}
    rejectedCourse "omits taught vocabulary" (changeOpening (\entries -> case NE.tail entries of first:rest -> first :| rest; _ -> error "Empty opening fixture"))
    rejectedCourse "assesses an untaught meaning" (changeOpening (\entries -> ("first-contact",EverydayTask AskName TypedRecall) NE.<| entries))
    let changeBill change = changeLessons (\lesson -> if lessonId lesson == "cafe-bill" then change lesson else lesson) base
        billTask selected assessment lesson = lesson{lessonSteps=fmap (\(sid,step) ->
            (sid,if sid == "bill-study" then Task (Communication (EverydayTask selected assessment)) else step)) (lessonSteps lesson)}
    rejectedCourse "everyday study step" (changeBill (billTask AskName TypedRecall))
    rejectedCourse "understandable without a context question" (changeBill (billTask (GiveName Lina) Study))
    rejectedCourse "does not match its teaching model" (changeBill (billTask AskName Study))
    rejectedCourse "no matching review family" (changeBill (\lesson -> lesson{lessonPhraseIntroductions=
        [(sid,item,ReviewFamilyId "missing-family") | (sid,item,_) <- lessonPhraseIntroductions lesson]}))
    french <- publishedCourse "a1-fr"
    let moveGate (ConstructionRecipe family recipe _) | family == ReviewFamilyId "give-name" =
            ConstructionRecipe family recipe "address-coming"
        moveGate recipe = recipe
        moved = french{sourceReviewRecipes=map moveGate (sourceReviewRecipes french)}
        requireName lesson
            | lessonId lesson == "address-coming" = lesson{lessonRequires="give-name" : lessonRequires lesson}
            | otherwise = lesson
    rejectedCourse "Lesson address-coming unlocks a review that needs skill give-name, which the lesson doesn't teach or require" moved
    delayed <- compileCourse registry (changeLessons requireName moved) >>= right
    assertBool "The delayed review requires the lesson that teaches names"
        ("name-exchange" `elem` Map.findWithDefault [] "address-coming" (coursePrerequisites delayed))
    mandarin <- publishedCourse "mandarin-writing"
    rejectedCourse "Main lesson depends on an optional activity" (changeLessons (\lesson -> case lessonId lesson of
        "first-contact" -> lesson{lessonTrack=ExtraLesson,lessonSkills=["writing"],lessonHelp=[HelpEntry "explain.writing" fixtureTitle []]}
        "phrasebook-writing" -> lesson{lessonTrack=CourseLesson,lessonSkills=[]}
        _ -> lesson) mandarin)
    rejectedCourse "Task precedes its vocabulary introduction" (changeLessons (\lesson ->
        if lessonId lesson == "first-contact" then case lessonSteps lesson of
            first :| rest -> lesson{lessonSteps=("early-production",Task (Produce (Word (lexical "Greeting_Phrase")) StrictOrthography)) :| (first:rest)}
        else lesson) base)

checkRestricted :: IO ()
checkRestricted = do
    paths <- loadGrammarPaths
    let bookLesson = fixtureLesson (("book",Introduce (lexical "book_N")) :| [])
    let missingResponsePath = overrideGrammarPath ResponseGrammar "/missing/response.pgf" paths
        missingEverydayPath = overrideGrammarPath EverydayGrammar "/missing/everyday.pgf" paths
    let single target cue lesson = fixtureCourse target (cue :| []) (lesson :| [])
        fox = lexical "fox_N"
        foxLesson = fixtureLesson (("fox",Introduce fox) :| [])
        cueCourse = single German Mandarin foxLesson
    loadResources paths [single Mandarin English foxLesson] >>= expectError "learning/cmn-Latn-pinyin (fox_N)"
    cueRegistry <- loadResources paths [cueCourse] >>= right
    compiledCue <- compileCourse cueRegistry cueCourse >>= right
    foxItem <- itemIn compiledCue fox
    assertEqual "an ordinary Han cue needs only its natural form" (Right "狐狸") (referenceFor Mandarin foxItem)

    learning <- loadRegistry paths (Set.singleton LearningGrammar) >>= right
    naturalBook <- resolveRequests learning (Set.fromList [GrammarRequest LearningGrammar (Natural lang) "book_N" | lang <- [Mandarin,English]]) >>= right
    compileCourse naturalBook (single Mandarin English bookLesson) >>= expectError "Undeclared GF request: learning/cmn-Latn-pinyin (book_N)"

    let alias = bookLesson{lessonSteps=lessonSteps bookLesson <> NE.singleton ("alias",Introduce (NamedItem "book"))}
        twoBooks = (single German English alias){sourceNamedItems=[("book",(LearningGrammar,"(book_N)"))]}
    books <- loadResources paths [twoBooks] >>= right
    compileCourse books twoBooks >>= expectError "Duplicate vocabulary expression"

    let student = Task (Produce (Word (lexical "student_N")) StrictOrthography)
        unassigned = single German English (fixtureLesson (("task",student) :| []))
    registryWithoutResponse <- loadResources missingResponsePath [unassigned] >>= right
    compileCourse registryWithoutResponse unassigned >>= expectError "Unassigned lesson vocabulary: lesson"

    let name = NamedItem "ask-name"
        family = ReviewFamilyId "ask-name"
        study = ("study",Task (Communication (EverydayTask AskName Study)))
        produce = ("produce",Task (Produce (Word name) StrictOrthography))
        optional steps = (fixtureLesson steps)
            {lessonId="names",lessonTrack=ExtraLesson,lessonCues=OnlyCues (English :| []),lessonPhraseIntroductions=[("study",name,family)]}
        namesCourse steps = (fixtureCourse German (English :| [Mandarin]) (bookLesson :| [optional steps]))
            {sourceNamedItems=[("ask-name",(EverydayGrammar,"NameQuestion"))]
            ,sourceReviewRecipes=[ConstructionRecipe family (EverydayCases [AskName] TypedRecall) "names"]}
        german = namesCourse (study :| [produce])
    names <- loadResources paths [german] >>= right
    compiledNames <- compileCourse names german >>= right
    lesson <- maybe (fail "Missing names lesson") pure (findLesson compiledNames "names")
    plan <- right (guidedPlan compiledNames English (LearnerFacts Set.empty [] []) lesson (AttemptSeed 17))
    map entryActivity plan @?= [AuthoredStep "study" (Just name), AuthoredStep "produce" Nothing]
    compileCourse names (namesCourse (produce :| [study])) >>= expectError "Task precedes its vocabulary introduction: names/produce"
    nameItem <- itemIn compiledNames name
    han <- right (preparedSurface names (GrammarRequest EverydayGrammar (Natural Mandarin) "NameQuestion"))
    assertEqual "an English-only lesson supplies a formatted Han vocabulary cue" (Right (han <> "？")) (referenceFor Mandarin nameItem)
    assertEqual "an English-only lesson has no pinyin for the cue" Nothing (itemPronunciation nameItem)
    assertEqual "an English-only lesson does not prepare pinyin" (Left "Undeclared GF request: everyday/cmn-Latn-pinyin (NameQuestion)")
        (preparedSurface names (GrammarRequest EverydayGrammar MandarinPinyin "NameQuestion"))

    let water = fixtureLesson (("water",Introduce (NamedItem "water")) :| [])
        namedOnly = (single German English water){sourceNamedItems=[("water",(EverydayGrammar,"DrinkLabel Water"))]}
    missingNamed <- loadResources missingEverydayPath [namedOnly]
    assertBool "a vocabulary-only course loads its declared grammar without a communication task" $ case missingNamed of
        Left err -> "everyday" `T.isInfixOf` err && "/missing/everyday.pgf" `T.isInfixOf` err
        Right _ -> False
  where
    itemIn course ref = right (maybe (Left (vocabKey ref)) Right (Map.lookup ref (courseVocabulary course)))

fixtureCourse :: Language -> NonEmpty Language -> NonEmpty LessonSource -> CourseSource
fixtureCourse target cues lessons = CourseSource
    { sourceId = "fixture", sourceGrammar = LearningGrammar, sourceTarget = target
    , sourceCues = cues, sourceDefaultCue = NE.head cues
    , sourceUnits = UnitSource "unit" fixtureTitle fixtureTitle lessons :| []
    , sourceTitle = fixtureTitle, sourceGoal = fixtureTitle
    , sourceNamedItems = [], sourcePools = [], sourceReviewRecipes = [], sourceIntents = [], sourceUnitChecks = []
    }

fixtureLesson :: NonEmpty (StepId, LessonStep) -> LessonSource
fixtureLesson steps = lessonSource CourseLesson "lesson" fixtureTitle steps

fixtureTitle :: Localized
fixtureTitle = localized ((English,"title") :| [(cue,"title") | cue <- selectorLanguages, cue /= English])

expectError :: T.Text -> Either T.Text a -> IO ()
expectError expected result = case result of
    Left err | expected `T.isInfixOf` err -> pure ()
             | otherwise -> fail ("Expected " <> show expected <> ", got " <> show err)
    Right _ -> fail ("Expected failure containing " <> show expected)
