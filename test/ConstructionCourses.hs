module ConstructionCourses (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import TestSupport (left, right)
import Palaver.Language
import Control.Monad (forM_, void)
import Data.Either (isRight)
import Data.List (sort)
import Data.List.NonEmpty qualified as NE
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)
import Data.Text (Text)
import Palaver.Content.Compile
import Palaver.Content.Communication
import Palaver.Content.Communication.Material (Assessment (TypedRecall))
import Palaver.Content.Communication.Response
import Palaver.Content.Course
import Palaver.Content.Curriculum.German qualified as German
import Palaver.Content.Load
import Palaver.Content.Vocabulary
import Palaver.Exercise.Attempt
import Palaver.Exercise.Shuffle (shuffle)
import Palaver.GF.Grammar (checkedText)
import Palaver.GF.Presentation (Presentation (Natural))
import Palaver.Exercise.Task
import Palaver.GF.Resources
import Palaver.Learning.Plan
import Palaver.Learning.Types

tests :: IO LoadedContent -> TestTree
tests published = testGroup "course construction"
    [ testCase "shuffle permutations" checkShuffle
    , testCase "published tasks and review eligibility" (published >>= checkPublished)
    , testCase "duplicate recipes and restricted courses" checkRecipes
    ]

checkShuffle :: IO ()
checkShuffle = do
    let orders xs = [shuffle (AttemptSeed n) xs | n <- [1..1000]]
        alphabet = "abcd" :: String
        binary = length (filter (== ("ab" :: String)) (orders "ab"))
    assertEqual "Empty and singleton shuffles (empty)" ("" :: String) (shuffle (AttemptSeed 0) "")
    assertEqual "Empty and singleton shuffles (singleton)" ("a" :: String) (shuffle (AttemptSeed 1) "a")
    assertEqual "Four items reach all their permutations (permutations)" [] (filter ((/= alphabet) . sort) (orders alphabet))
    assertEqual "Four items reach all their permutations (all orders)" 24 (Set.size (Set.fromList (orders alphabet)))
    assertBool "Both orders of a binary choice occur regularly" (binary > 400 && binary < 600)

checkPublished :: LoadedContent -> IO ()
checkPublished published = do
    let requiredTargets = Set.fromList ["en","sv","de","fi","cs","cmn-Hans","fr"]
    assertEqual "Published courses cover the supported target languages" Set.empty
        (requiredTargets `Set.difference` Set.fromList (map courseTargetTag (Map.elems (loadedCourses published))))
    mandarin <- right (maybe (Left ("Mandarin" :: Text)) Right (Map.lookup "mandarin-writing" (loadedCourses published)))
    let freshFacts = LearnerFacts Set.empty [] []
        canStart course facts key = case findLesson course key of
            Just lesson -> isRight (guidedPlan course (courseDefaultCue course) facts lesson (AttemptSeed 7))
            Nothing -> error ("Unknown lesson " <> show key)
    forM_ (Map.elems (loadedCourses published)) $ \course ->
        forM_ [(task,items) | task@(PreparedMatch items) <- Map.elems (courseTasks course)] $ \(task,items) ->
            forM_ [0..99] $ \seed -> do
                board <- right (realizeTask (courseTarget course) (courseDefaultCue course) (AttemptSeed seed) task)
                case board of
                    MatchData (MatchBoard pairs order) -> do
                        let keys = map matchKey pairs
                        assertEqual "Every authored pair appears" (sort (map (checkedText . expressionTree) items)) (sort keys)
                        assertEqual "A seed reproduces both columns" (Right board) (realizeTask (courseTarget course) (courseDefaultCue course) (AttemptSeed seed) task)
                        assertEqual "Matching columns contain the same pairs (pairs)" (Set.fromList keys) (Set.fromList order)
                        assertEqual "Matching columns contain the same pairs (count)" (length keys) (length order)
                        assertEqual "Column positions never reveal the matching answers" [] (filter (uncurry (==)) (zip keys order))
                    _ -> fail "Expected a matching board"
    assertBool "Writing can prepare its source phrases within the lesson" (canStart mandarin freshFacts "phrasebook-writing")
    assertBool "Writing does not require unrelated echo lessons" (canStart mandarin freshFacts{completedLessons=["first-contact"]} "phrasebook-writing")
    assertBool "An independent response lesson remains accessible" (canStart mandarin freshFacts "echo-possession")
    germanCourse <- right (maybe (Left ("German" :: Text)) Right (Map.lookup "a1-de" (loadedCourses published)))
    let taskAt courseKey lesson step = do
            course <- right (maybe (Left courseKey) Right (Map.lookup courseKey (loadedCourses published)))
            prepared <- right (maybe (Left (unLessonId lesson <> "/" <> unStepId step)) Right (Map.lookup (lesson,step) (courseTasks course)))
            right (realizeTask (courseTarget course) English (AttemptSeed 11) prepared)
    forM_ [("a1-sv","things-one","produce-fox","a fox","en räv")
          ,("a1-sv","things-two","produce-house","a house","ett hus")
          ,("a1-de","things-one","produce-fox","the fox","der Fuchs")
          ,("a1-de","things-two","produce-house","the house","das Haus")
          ,("a1-sv","simple-descriptions","produce-red-fox","the fox is red","räven är röd")] $ \(course,lesson,step,prompt,answer) -> do
        task <- taskAt course lesson step
        case task of
            ProductionData ProductionCard{productionPrompt,productionAnswers} -> do
                assertEqual "Production cue" prompt productionPrompt
                assertBool ("Expected production answer " <> show answer) (answer `elem` productionAnswers)
            _ -> fail "Missing authored production task"
    forM_ [("cloze-red-fox","the fox is red","räven är","röd","rött")
          ,("cloze-cold-house","the house is cold","huset är","kallt","kall")] $ \(step,cue,prefix,correct,wrong) -> do
        task <- taskAt "a1-sv" "simple-descriptions" step
        case task of
            ClozeData (ClozeCard prompt before answer after choices) -> do
                assertEqual "Cloze isolates the inflected adjective and contrasts agreement (prompt)" cue prompt
                assertEqual "Cloze isolates the inflected adjective and contrasts agreement (before)" prefix before
                assertEqual "Cloze isolates the inflected adjective and contrasts agreement (answer)" correct answer
                assertEqual "Cloze isolates the inflected adjective and contrasts agreement (after)" "" after
                assertEqual "Cloze isolates the inflected adjective and contrasts agreement (choices)" (Set.fromList [correct,wrong]) (Set.fromList choices)
            _ -> fail "Missing authored adjective cloze"
    swedishCourse <- right (maybe (Left ("Swedish" :: Text)) Right (Map.lookup "a1-sv" (loadedCourses published)))
    let registry = loadedRegistry published
        grammarId = courseGrammar swedishCourse
    profiles <- right $ Map.fromList <$> traverse (\lang -> (lang,) <$> registryProfile registry grammarId (Natural lang))
        (Swedish : NE.toList (courseCues swedishCourse))
    let adjectiveCloze noun contrast = Cloze (ClozeSpec (PredicateAdjective (lexical noun) (lexical "cold_A")) (lexical "cold_A")
            [(PredicateAdjective (lexical contrast) (lexical "cold_A"),lexical "cold_A")] ["descriptions"])
        prepareSwedish = prepareTask registry grammarId Swedish profiles (courseVocabulary swedishCourse) Map.empty
    let boardItems = map (Word . lexical) ["fox_N","dog_N","house_N","car_N","red_A","cold_A"]
    forM_ [2..6] $ \n -> do
        board <- prepareSwedish (MatchItems (take n boardItems))
        if n >= 3 && n <= 5 then void (right board) else void (left board)
    recombined <- prepareSwedish (adjectiveCloze "apple_N" "car_N") >>= right
    unseen <- right (realizeTask Swedish English (AttemptSeed 1) recombined)
    case unseen of
        ClozeData (ClozeCard prompt before correct after choices) -> do
            assertEqual "An unauthored constituent recombination preserves agreement and spans (prompt)" "the apple is cold" prompt
            assertEqual "An unauthored constituent recombination preserves agreement and spans (before)" "äpplet är" before
            assertEqual "An unauthored constituent recombination preserves agreement and spans (answer)" "kallt" correct
            assertEqual "An unauthored constituent recombination preserves agreement and spans (after)" "" after
            assertEqual "An unauthored constituent recombination preserves agreement and spans (choices)" (Set.fromList ["kallt","kall"]) (Set.fromList choices)
        _ -> fail "Expected a composed cloze"
    collapsed <- prepareSwedish (adjectiveCloze "fox_N" "dog_N")
    void (left collapsed)
    meaningContrast <- prepareSwedish (Cloze (ClozeSpec
        (PredicateAdjective (lexical "fox_N") (lexical "cold_A")) (lexical "cold_A")
        [(PredicateAdjective (lexical "fox_N") (lexical "red_A"),lexical "red_A")] ["descriptions"])) >>= right
    meaningTask <- right (realizeTask Swedish English (AttemptSeed 2) meaningContrast)
    case meaningTask of
        ClozeData (ClozeCard prompt before correct after choices) -> do
            assertEqual "The cue disambiguates grammatical forms with different meanings (prompt)" "the fox is cold" prompt
            assertEqual "The cue disambiguates grammatical forms with different meanings (before)" "räven är" before
            assertEqual "The cue disambiguates grammatical forms with different meanings (answer)" "kall" correct
            assertEqual "The cue disambiguates grammatical forms with different meanings (after)" "" after
            assertEqual "The cue disambiguates grammatical forms with different meanings (choices)" (Set.fromList ["kall","röd"]) (Set.fromList choices)
        _ -> fail "Expected a meaning contrast"
    assertBool "Article practice starts locked" (not (canStart germanCourse freshFacts "things-two"))
    assertBool "The first article lesson unlocks practice" (canStart germanCourse freshFacts{completedLessons=["things-one"]} "things-two")
    forM_ [("a1-de",ArticleData (ArticleCard "Katze" ["das","der","die"] "die")),("a1-sv",ArticleData (ArticleCard "katt" ["en","ett"] "en"))] $ \(cid,expected) -> do
        course <- maybe (fail "Missing article course") pure (Map.lookup cid (loadedCourses published))
        let card = VocabularyBinding (ArticleRecall (lexical "cat_N"))
        assertEqual "Gender reviews use the compiled noun and seeded choices" (Right expected) (reviewTask course English (AttemptSeed 17) card)
    french <- right (maybe (Left ("French" :: Text)) Right (Map.lookup "a1-fr" (loadedCourses published)))
    forM_ [("book_N","shū"),("apple_N","píngguǒ"),("student_N","xuéshēng"),("tired_A","lèi"),("cold_A","lěng")
          ,("Greeting_Phrase","nǐ hǎo"),("Leaving_Phrase","zàijiàn"),("Gratitude_Phrase","xièxie")
          ,("ThanksResponse_Phrase","bú kèqi"),("PoliteAttention_Phrase","qǐngwèn"),("Apology_Phrase","duìbuqǐ")] $ \(symbol,pinyin) -> do
        item <- right (maybe (Left symbol) Right (Map.lookup (lexical symbol) (courseVocabulary mandarin)))
        assertEqual "Mandarin introductions and meaning reviews need lexical pinyin" (Just pinyin) (itemPronunciation item)
    verb <- right (maybe (Left ("come" :: Text)) Right (Map.lookup (lexical "come_V") (courseVocabulary french)))
    assertEqual "French vocabulary must use the RGL citation form" (Right "venir") (referenceFor French verb)
    work <- right (maybe (Left ("work" :: Text)) Right (Map.lookup (lexical "work_V") (courseVocabulary french)))
    assertEqual "French teaches a complete standalone work question (reference)" (Right "travailler") (referenceFor French work)
    assertBool "French teaches a complete standalone work question (no go)" (Map.notMember (lexical "go_V") (courseVocabulary french))
    let family = ConstructionRecall (ReviewFamilyId "possession-echo")
        book = lexical "book_N"; apple = lexical "apple_N"
        facts = LearnerFacts (Set.singleton book) ["echo-possession"] []
        selected = Just (Set.singleton apple)
        now = UTCTime (fromGregorian 2025 1 2) 0
        plan cue progress pool = selectReviews (reviewQueue now mandarin cue progress pool (Map.singleton family now))
        absent = plan English facts selected (AttemptSeed 7)
    assertEqual "Due family must not bypass unintroduced filtered candidates" [] absent
    let introduced = facts{introducedItems=Set.fromList [book,apple]}
        unfiltered = plan English introduced Nothing (AttemptSeed 7)
        resolved entries = [task | entry <- entries, entryCard entry == Just family, Just binding <- [entryBinding entry]
            , Right (CommunicationData (CommunicationCard task _)) <- [reviewTask mandarin English (entrySeed entry) binding]]
        chosen = resolved unfiltered
        eligible = [ResponseTask ShortEcho (ResponseCase Possession noun) TypedRecall | noun <- ["book_N","apple_N"]]
    assertEqual "Seeded reviews repeat an eligible binding (count)" 1 (length chosen)
    assertEqual "Seeded reviews repeat an eligible binding (eligible)" [] (filter (`notElem` eligible) chosen)
    assertEqual "Seeded reviews repeat an eligible binding (repeat)" unfiltered (plan English introduced Nothing (AttemptSeed 7))
    let ready = plan English introduced selected (AttemptSeed 7)
        constructions = resolved ready
    assertEqual "All review paths must freeze the eligible filtered case" [ResponseTask ShortEcho (ResponseCase Possession "apple_N") TypedRecall] constructions
    let counts = plan English introduced selected (AttemptSeed 1)
    assertEqual "Counts and queue eligibility must agree independently of seed" (length ready) (length counts)
    forM_ [freshFacts,introduced] $ \progress -> do
        let queue = reviewQueue now mandarin English progress Nothing Map.empty
            action = nextPracticeAction mandarin English progress [] queue
        forM_ [0,17,101] $ \seed ->
            assertEqual "Practice availability agrees with seeded planning"
                (not (null (mixedPracticePlan mandarin English progress queue (AttemptSeed seed)))) (action == StartPractice)
    let emptyGate = plan English introduced{completedLessons=[]} selected (AttemptSeed 7)
    assertEqual "Due construction still needs its instruction gate" [] (filter ((== Just family) . entryCard) emptyGate)
    let frenchQueue = plan French introduced selected (AttemptSeed 7)
    assertEqual "A narrow construction family cannot restrict or enter another locale's vocabulary queue (family)" [] (filter ((== Just family) . entryCard) frenchQueue)
    assertBool "A narrow construction family cannot restrict or enter another locale's vocabulary queue (non-empty)" (not (null frenchQueue))
    forM_ ["a1-en","a1-fi","a1-cs","a1-fr"] $ \key -> do
        course <- right (maybe (Left key) Right (Map.lookup key (loadedCourses published)))
        forM_ ["Greeting_Phrase","Leaving_Phrase","Gratitude_Phrase","ThanksResponse_Phrase","PoliteAttention_Phrase","Apology_Phrase"] $ \symbol -> do
            item <- right (maybe (Left symbol) Right (Map.lookup (lexical symbol) (courseVocabulary course)))
            forM_ (courseCues course) $ \cue -> do
                _ <- right (referenceFor cue item)
                pure ()
        assertBool "Course includes the first-contact lesson" (findLesson course "first-contact" /= Nothing)

checkRecipes :: IO ()
checkRecipes = do
    paths <- loadGrammarPaths
    let old = German.course
        recipes = sourceReviewRecipes old
        repeated = old{sourceReviewRecipes=recipes <> recipes}
    resources <- loadResources paths [repeated] >>= right
    compiled <- compileCourse resources repeated >>= right
    original <- compileCourse resources old >>= right
    assertEqual "Repeated declarations merge into one memory per objective" (courseReviews original) (courseReviews compiled)
    let changeLessons change source = source{sourceUnits=fmap (\unit -> unit{unitLessons=fmap change (unitLessons unit)}) (sourceUnits source)}
        narrowed = changeLessons (\lesson -> if lessonId lesson == "things-one" then lesson{lessonCues=OnlyCues (English :| [])} else lesson) old
        unknown = changeLessons (\lesson -> lesson{lessonCues=OnlyCues (German :| [])}) old
        incomplete = changeLessons (\lesson -> lesson{lessonHelp=[entry{helpText=localized ((English,"one") :| [])} | entry <- lessonHelp lesson]}) old
        duplicate = old{sourceGoal=localized ((English,"one") :| [(English,"two")])}
    forM_ [narrowed,unknown,incomplete,duplicate] $ \invalid -> do
        result <- compileCourse resources invalid
        void (left (void result)) -- Publication rejects unavailable prerequisites, undeclared lesson cues and missing localized instruction
    forM_ [Finnish :| [Finnish], German :| [], sourceCues old] $ \excluded -> do
        let invalid = changeLessons (\lesson -> lesson{lessonCues=ExceptCues excluded}) old
        result <- compileCourse resources invalid
        void (left (void result)) -- Exclusions must be distinct course cues and leave an available language
    replyLessons <- right (maybe (Left ("Missing reply lesson" :: Text)) Right (NE.nonEmpty [lesson | unit <- NE.toList (sourceUnits old),lesson <- NE.toList (unitLessons unit),lessonId lesson == "everyday-replies"]))
    let compact = old{sourceUnits=UnitSource "reply-fixture" (sourceTitle old) (sourceGoal old) replyLessons :| [],sourceCues=English :| [Swedish]
        ,sourcePools=[],sourceIntents=[],sourceUnitChecks=[],sourceReviewRecipes=[r | r@ConstructionRecipe{} <- recipes]}
    compactResources <- loadResources paths [compact] >>= right
    compactCourse <- compileCourse compactResources compact >>= right
    assertEqual "Task-only support must not enroll vocabulary (vocabulary)" Map.empty (courseVocabulary compactCourse)
    assertEqual "Task-only support must not enroll vocabulary (reviews)" 2 (Map.size (courseReviews compactCourse))
