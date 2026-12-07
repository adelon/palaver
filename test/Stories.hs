module Stories (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Palaver.Content.Load (LoadedContent (..))
import TestSupport (left, right)
import TaskFixture (fixedTask)
import Control.Monad (forM_, foldM, void)
import Data.Aeson (object, (.=))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import Palaver.Content.Localized (translations)
import Palaver.Content.Story
import Palaver.Content.Curriculum.Stories.TheMitten qualified as Mitten
import Palaver.Content.Curriculum.Stories.KukkoJaKana qualified as Kukko
import Palaver.Db.Connection
import Palaver.Exercise.Attempt
import Palaver.Exercise.Production (ProductionCheck (NotChecked))
import Palaver.Exercise.Story
import Palaver.Exercise.Task
import Palaver.GF.Interlinear
import Palaver.GF.Grammar
import Palaver.GF.Types (GFExpr (..), RootCat (..))
import Palaver.GF.Resources
import Palaver.Learning.Store
import Palaver.Learning.Task
import Palaver.Learning.Types
import Palaver.Speech.Plan
import Palaver.Types (AttemptId (..))
import Palaver.Language (Language (..))
import Palaver.GF.Presentation (Presentation (Natural, EnglishInterlinear))

tests :: IO LoadedContent -> TestTree
tests published = testGroup "stories"
    [ testCase "interlinear envelopes" checkEnvelopeFormats
    , testCase "English interlinear excludes missing lexical entries" $ do
        registry <- loadedRegistry <$> published
        grammar <- right (registryGrammar registry StoryGrammar)
        english <- right (registryProfile registry StoryGrammar EnglishInterlinear)
        tree <- right (checkExpression grammar "NP_Utt (BareNP water_N)")
        void (linearizeFields grammar english tree ["palaverInterlinear"] >>= left)
    , testCase "story constructions" (published >>= checkConstructions . loadedRegistry)
    , testCase "The Mitten" (published >>= exercise Mitten.story . loadedRegistry)
    , testCase "Kukko ja kana" (published >>= exercise Kukko.story . loadedRegistry)
    ]

checkConstructions :: Registry -> IO ()
checkConstructions registry = do
    grammar <- right (registryGrammar registry StoryGrammar)
    let knowledge knower owner = "KnowingPossessionPastS (DefNP " <> knower <> ") (UseV_VP say_V) (MentionedNP " <> owner <> ") (DefNP cup_N)"
        transfer verb = "Sentence_Utt (PresentProDropS FirstSingular_Person (TransferToAddressee_VP " <> verb <> "))"
        fireAt noun = "PastPosS (UsePronNP he_Pron) (ComplV2_VP fireAt_V2 Total_Object (InanimatePronNP " <> noun <> "))"
        render cue source = do
            presentation <- right (registryProfile registry StoryGrammar (Natural cue))
            tree <- right (checkExpression grammar source)
            normalizeGFText <$> (linearizeChecked grammar presentation tree >>= right)
    -- Depending on the RGL revision, Czech this_Pron is neuter "toto" or masculine "tento".
    forM_ [(French,["celui-ci"]), (Czech,["toto","tento"]), (Mandarin,["这"])] $ \(cue,forms) -> do
        lemma <- render cue "this_Pron"
        assertBool (show cue <> " demonstrative gloss: " <> T.unpack lemma) (lemma `elem` forms)
    forM_ [(German,fireAt "sauna_N","er beschoss sie")
          ,(German,fireAt "house_N","er beschoss es")
          ,(French,fireAt "book_N","il a tiré sur lui")
          ,(French,"SeeMittenMoving_S (DefNP hen_N)","la poule a vu la moufle bouger")
          ,(French,"NegPastExistentialS there_Adv be_V water_N","là, il n'y avait pas d'eau")
          ,(French,"NegPastExistentialS (SpatialNP_Adv StaticLocation_Rel (DefNP sauna_N)) be_V rooster_N","dans le sauna, il n'y avait pas de coq")
          ,(French,knowledge "hen_N" "hostess_N","la poule a dit, parce que la poule savait que l'hôtesse avait la tasse")
          ,(French,knowledge "hen_N" "cobbler_N","la poule a dit, parce que la poule savait que le cordonnier avait la tasse")
          ,(Czech,knowledge "hen_N" "hostess_N","řekla, protože věděla, že hospodyně má hrnek")
          ,(Czech,knowledge "rooster_N" "hostess_N","řekl, protože věděl, že hospodyně má hrnek")
          ,(Mandarin,transfer "give_V3","我给你。")
          ,(Mandarin,transfer "bring_V3","我给你带来。")
          ,(Mandarin,transfer "take_V3","我送给你。")
          ,(Mandarin,"Sentence_Utt (PresentProDropS SecondSingular_Person (ComplV3_VP give_V3 Total_Object (DefNP book_N) (UsePronNP i_Pron)))","你给我书。")
          ,(Mandarin,"Sentence_Utt (PresentProDropS SecondSingular_Person (ComplV3_VP bring_V3 Total_Object (DefNP book_N) (UsePronNP i_Pron)))","你给我带来书。")
          ,(Mandarin,"Sentence_Utt (PresentProDropS SecondSingular_Person (ComplTakeV3_VP take_V3 Total_Object (DefNP book_N) (UsePronNP i_Pron)))","你把书送给我。")
          ,(Czech,"NegPastExistentialS there_Adv be_V rooster_N","nebyl tam kohout")
          ,(Czech,"NegPastExistentialS there_Adv be_V car_N","nebylo tam auto")
          ,(Czech,"PastPosS (CoordNP and_Conj (DefNP hen_N) (DefNP hen_N)) (UseV_VP go_V)","slepice a slepice šly")
          ,(Czech,"PastPosS (CoordNP and_Conj (DefNP rooster_N) (DefNP hen_N)) (AdvVP (UseV_VP go_V) (SpatialNP_Adv Destination_Rel (DefNP sauna_N)))","kohout a slepice šli do sauny")] $ \(cue,source,expected) -> do
        actual <- render cue source
        assertEqual (show cue <> " linearization of " <> T.unpack source) expected actual

exercise :: StorySpec -> Registry -> IO ()
exercise spec registry = do
    let cues = map fst (NE.toList (translations (storyTitles spec)))
    presentations <- prepareStory registry (storyTarget spec) cues spec >>= right
    assertEqual "Every declared story cue is prepared" (Set.fromList cues) (Map.keysSet presentations)
    forM_ (Map.elems presentations) $ \story -> do
        assertBool "Every passage has a meaning cue" (all (not . T.null . utteranceNaturalTranslation . beatUtterance) (storyPassages story))
        if storyTarget spec == Finnish then assertBool "Finnish morpheme support survives preparation" (any hasMorphemes [cell | beat <- NE.toList (storyPassages story),cell <- NE.toList (utteranceCells (beatUtterance beat))]) else pure ()
    story <- maybe (fail "Missing story presentation") pure (Map.lookup (if storyTarget spec == English then German else English) presentations)
    exerciseStory story

  where
    hasMorphemes InterlinearLexicalWord{cellMorphemeText=Just _} = True
    hasMorphemes _ = False

checkEnvelopeFormats :: IO ()
checkEnvelopeFormats = do
    let marker name = "__PALAVER_IL_" <> name <> "__"
        decode = decodeInterlinearEnvelope . T.unwords
        lexical version surface morphemes = decode $
            map marker [version, "CELLS", "LEX", "SURFACE"] <> [surface, marker "FIELD_END"]
            <> morphemes <> map marker ["ROOT", "V3", "EXPR"] <> ["sample_V3"]
            <> map marker ["INHERENT", "FIELD_END", "FORMS", "FIELD_END", "CELL_END", "END"]
        expected pieces = Right (InterlinearCells (RawLexicalCell "word"
            (LexicalConceptRef (RootCat "V3") (GFExpr "sample_V3")) [] [] pieces NE.:| []))
        segments = [marker "MORPHEMES", "word", marker "FIELD_END"]
    assertEqual "V1 retains the unsupported sentinel" (Right InterlinearUnsupported) (decode (map marker ["V1", "UNSUPPORTED", "END"]))
    -- V1 rejects even an otherwise complete punctuation cell
    void (left (decode (map marker ["V1", "CELLS", "PUNCT", "DOT", "CELL_END", "END"])))
    assertEqual "V2 accepts an unsegmented V3 verb" (expected Nothing) (lexical "V2" "word" [])
    void (left (lexical "V3" "word" [])) -- A V3 lexical cell requires morphemes
    assertEqual "V3 decodes aligned morphemes" (expected (Just "word")) (lexical "V3" "word" segments)
    void (left (lexical "V3" (marker "N") segments)) -- A root marker cannot occur in a surface

exerciseStory :: Story -> IO ()
exerciseStory story = withDatabase (DatabasePath ":memory:") $ \conn -> do
    right =<< initialize conn "story-fixture"
    SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    now <- getCurrentTime
    let task = StoryData story
        rid = RunId "story"; aid = AttemptId "story"
        target = utteranceTargetLanguage (beatUtterance (NE.head (storyPassages story)))
        cue = utteranceLearnerLanguage (beatUtterance (NE.head (storyPassages story)))
        submit action _ = right =<< completeAttempt "story-fixture" (fixedTask task) conn "learner" now aid
            (StorySubmission action) (evaluateSubmission NotChecked (StorySubmission action))
        sound attempt index = lookup ("beat:" <> T.pack (show index)) (availableSpeechParts (Set.singleton target) target attempt)
        stateOf attempt = right (readStoryState story (attemptState attempt))
    _ <- right =<< startRun "story-fixture" conn "learner" rid "story-course" (Guided "story") cue [PlanEntry (AuthoredStep "read" Nothing) (AttemptSeed 27)]
    first <- right =<< createAttempt "story-fixture" (fixedTask task) conn "learner" aid rid 0
    void (left (readStoryState story (object ["cursor" .= length (storyPassages story),"responses" .= ([] :: [Int])]))) -- A corrupted cursor cannot skip story questions
    final <- foldM (\attempt (index,beat) -> do
        state <- stateOf attempt
        assertEqual "The saved cursor addresses the current passage" index (storyCursor state)
        assertEqual "Future passage audio is unavailable" Nothing (sound attempt (index+1))
        ready <- case storyAnswer beat of
            Nothing -> do
                assertBool "Current reading is playable" (sound attempt index /= Nothing)
                pure attempt
            Just answer -> do
                assertEqual "An unanswered question's audio is withheld" Nothing (sound attempt index)
                let wrongs = [choice | Just blank <- [beatBlank beat],choice <- blankChoices blank,choice /= answer]
                wrong <- case wrongs of value:_ -> pure value; [] -> fail "Missing distractor"
                tried <- submit (ChooseStory index wrong) attempt
                duplicate <- submit (ChooseStory index wrong) tried
                assertEqual "Wrong answers persist without duplicated retries or completion: state" (attemptState tried) (attemptState duplicate)
                assertEqual "Wrong answers persist without duplicated retries or completion: result" Nothing (attemptResult tried)
                reloaded <- right =<< findAttempt "story-fixture" (fixedTask task) conn "learner" aid
                assertEqual "Reload preserves retries and disclosure: attempt" duplicate reloaded
                assertEqual "Reload preserves retries and disclosure: audio" Nothing (sound reloaded index)
                let action = if even index then RevealStory index else ChooseStory index answer
                disclosed <- submit action reloaded
                assertBool "Correct/revealed answer unlocks audio but still permits reading: audio" (sound disclosed index /= Nothing)
                assertEqual "Correct/revealed answer unlocks audio but still permits reading: result" Nothing (attemptResult disclosed)
                pure disclosed
        advanced <- submit (ContinueStory index) ready
        repeated <- submit (ContinueStory index) advanced
        assertEqual "Repeated Continue never advances twice" repeated advanced
        pure advanced) first (zip [0..] (NE.toList (storyPassages story)))
    state <- stateOf final
    assertBool "Final cursor and guided completion commit together: cursor" (storyFinished story state)
    assertEqual "Final cursor and guided completion commit together: evidence" (Just GuidedPractice) (fmap resultEvidence (attemptResult final))
    assertEqual "The completed transcript is fully playable" (length (storyPassages story)) (length (availableSpeechParts (Set.singleton target) target final))
    [SQL.Only events] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
    assertEqual "Story reading does not enroll incidental vocabulary or schedule reviews" 0 events
