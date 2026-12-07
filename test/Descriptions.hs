module Descriptions (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import TestSupport (left, right)
import Palaver.Exercise.Match (MatchFeedback (..), MatchSide (..), matchFeedbackText, matchSideText, parseMatchSide)
import Palaver.Content.Communication (CommunicationTask (PhraseTask))
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary (VocabId (LexicalItem))
import Palaver.Exercise.Live (CommunicationFeedback (..), CommunicationState (..), Exercise (CommunicationExercise), communicationFeedbackCode, decodeExercise, exerciseStateValue)
import Palaver.Exercise.Production
import Palaver.Exercise.Task (CommunicationCard (..))
import Palaver.Types.Code (parseCode)
import Palaver.Web.InteractionAction
import Data.Aeson (object, withObject, (.:), (.=))
import Data.Map.Strict qualified as Map
import Palaver.Language (Language (..), languageTag)
import Control.Exception (bracket)
import Control.Monad (foldM, forM_, void, when)
import Data.Aeson (eitherDecodeStrict')
import Data.Aeson.Types (parseEither)
import Data.Text qualified as T
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)
import Database.SQLite.Simple qualified as SQL
import Palaver.Content.Load
import Palaver.Db.Connection
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Interaction.Engine qualified as I
import Palaver.Interaction.Json qualified as J
import Palaver.Interaction.Types qualified as I
import Palaver.Learning.Problem
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Store qualified as Store
import Palaver.Learning.Types
import Palaver.Speech.Plan
import Palaver.Web.Forms (decodeInteractionForm, boundedDecimal)

tests :: IO LoadedContent -> TestTree
tests published = testGroup "descriptions"
    [ testCase "literal action and assessment codes" checkCodes
    , testCase "saved feedback codes" checkFeedbackCodes
    , testCase "saved whole answer" checkSavedWholeAnswer
    , testCase "form and revision fields" checkInteractionForm
    , testCase "guided and practice histories in every supported cue" (published >>= checkHistories)
    ]

checkHistories :: LoadedContent -> IO ()
checkHistories content =
    bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
        let learning = Service.Learning "fixture-build" db content
        withAppDb db $ \conn -> do
            right =<< Store.initialize conn "fixture-build"
            SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
        forM_ [("a1-sv",Swedish,[English,German,Czech,Mandarin,French]),("a1-de",German,[English,Swedish])] $ \(course,target,cues) ->
            forM_ cues $ \cue -> forM_ (False : [True | cue == English]) $ \mixed -> do
                let create step suffix = do
                        let rid = RunId (unCourseId course <> languageTag cue <> suffix <> if mixed then "-practice" else "")
                            kind = if mixed then MixedPractice else Guided "simple-descriptions"
                            activity = if mixed then PracticeStep "simple-descriptions" step else AuthoredStep step Nothing
                        _ <- right =<< Service.withStore learning (\conn -> Store.startRun "fixture-build" conn "learner" rid course kind cue [PlanEntry activity (AttemptSeed 17)])
                        (_,_,view) <- right =<< Service.loadRun learning "learner" rid
                        case view of Service.Exercise a -> pure a; _ -> fail "Expected description"
                    state attempt = do
                        (_,_,current) <- right =<< Service.getAttempt learning "learner" (attemptId attempt)
                        (generated,runtime) <- right (Service.requestedInteraction current)
                        assertEqual "History round-trips for every published cue" (Right (I.runtimeState runtime)) (parseEither J.parseState (J.stateValue (I.runtimeState runtime)))
                        pure (current,generated,runtime)
                    act attempt command = do
                        (_,_,runtime) <- state attempt
                        right =<< Service.interactionAction learning "learner" (attemptId attempt) (I.revision runtime) command
                    finish attempt = do
                        completed <- right =<< Service.finishInteraction learning "learner" (attemptId attempt)
                        duplicate <- right =<< Service.finishInteraction learning "learner" (attemptId attempt)
                        assertEqual "Description completion is idempotent" duplicate completed
                        assertEqual "Descriptions remain guided practice" (Just GuidedPractice) (fmap resultEvidence (attemptResult completed))
                        assertBool "Completed description permits model audio" (lookup "model" (availableSpeechParts (Set.singleton target) target completed) /= Nothing)
                first <- create "red-house" "sentence"
                when (course == "a1-sv" && cue == English && not mixed) $ do
                    (_,generated,_) <- state first
                    descriptionPaths generated
                    forM_ [I.WholeTreeLimit,I.WholeTimeLimit,I.WholeCheckUnavailable] $ \observation -> do
                        let before = I.initialRuntime generated
                            record = I.InteractionRecord (UTCTime (fromGregorian 2026 1 1) 0) English
                                (I.SubmitWhole ("my draft",observation))
                        case I.advanceEvent generated before record of
                            Right (Just pending) -> do
                                assertBool "An inconclusive check saves exactly one pending submission: not ready" (not (I.ready pending))
                                assertEqual "An inconclusive check saves exactly one pending submission: history" [record] (I.runtimeHistory pending)
                                saved <- right (parseEither J.parseState (J.stateValue (I.runtimeState pending)))
                                restored <- right (I.replayInteraction generated saved)
                                assertEqual "Replaying an inconclusive check restores its feedback" (I.runtimeFeedback pending) (I.runtimeFeedback restored)
                                assertBool "Replaying an inconclusive check restores its feedback: feedback exists" (not (null (I.runtimeFeedback pending)))
                            _ -> fail "Expected a pending description check"
                assertEqual "Audio cannot reveal an unanswered description" [] (availableSpeechParts (Set.singleton target) target first)
                early <- Service.finishInteraction learning "learner" (attemptId first)
                assertEqual "An early finish can be retried after the final action" (Left ActivityConflict) early
                let wrongAnswer = I.SubmitSlot I.SubjectSlot "<draft>"
                wrong <- act first wrongAnswer
                when (course == "a1-sv" && cue == English && not mixed) $ do
                    (_,generated,after) <- state wrong
                    let originalRevision = I.revision (I.initialRuntime generated)
                    assertBool "An incorrect slot answer leaves the slot available" (I.actionAllowed generated after wrongAnswer)
                    retry <- Service.interactionAction learning "learner" (attemptId wrong) originalRevision wrongAnswer
                    assertEqual "The service rejects a stale revision" (Left ActivityConflict) retry
                    (_,_,saved) <- state wrong
                    assertEqual "A stale retry leaves the saved history intact" (I.runtimeHistory after) (I.runtimeHistory saved)
                (_,_,reopened) <- right =<< Service.loadRun learning "learner" (attemptRun wrong)
                assertEqual "Reloading preserves the saved description attempt" (Service.Exercise wrong) reopened
                compared <- if target == Swedish then do
                    response <- act wrong (I.SubmitSlot I.AdjectiveSlot "röd")
                    (_,generated,runtime) <- state response
                    let blocks = [(I.blockRole block, I.blockText (I.contextLearnerLanguage (I.interactionContext generated)) block) | block <- I.runtimeFeedback runtime]
                    assertEqual "The saved red-house task explains the wrong agreement with the car's cue and sentence"
                        [] (filter (`notElem` blocks) [("comparison-cue","en bil"),("comparison","bilen är röd")])
                    pure response
                  else pure wrong
                let other = if target == Swedish then "huset är kallt" else "das Haus ist kalt"
                alternative <- act compared (I.SubmitWhole other)
                (_,_,otherRuntime) <- state alternative
                assertBool "A recognized different meaning does not complete the task: not ready" (not (I.ready otherRuntime))
                assertEqual "A recognized different meaning does not complete the task: last event"
                    [I.SubmitWhole (other, I.WholeOtherInterpretations)] (take 1 (reverse (map I.recordEvent (I.runtimeHistory otherRuntime))))
                let answer = if target == Swedish then "Huset är rött." else "Das Haus ist rot."
                correct <- act alternative (I.SubmitWhole answer)
                (_,_,correctRuntime) <- state correct
                assertBool "A complete written sentence succeeds in every cue language" (I.ready correctRuntime)
                finish correct
                assisted <- create "red-house" "assisted"
                shown <- act assisted (I.Demonstrate I.FillSubject)
                helped <- act shown (I.RevealHint I.FillAdjective I.HintTwo)
                (_,_,helpRuntime) <- state helped
                assertBool "Optional help preserves an unfinished task: not ready" (not (I.ready helpRuntime))
                assertBool "Optional help preserves an unfinished task: hints" (not (null (I.runtimeHints helpRuntime)))
                solved <- act helped I.DemonstrateRemaining
                (_,_,solvedRuntime) <- state solved
                assertBool "Demonstrated steps can finish the description: ready" (I.ready solvedRuntime)
                assertBool "Demonstrated steps can finish the description: models" (not (null (I.runtimeModels solvedRuntime)))
                finish solved
                forM_ [entry | target == Swedish, entry <-
                    [("red-car","Bilen är röd."),("red-house","Huset är rött.")
                    ,("cold-house","Huset är kallt."),("red-fox","Räven är röd.")
                    ,("cold-car","Bilen är kall."),("red-apple","Äpplet är rött.")]] $ \(step,expectedSentence) -> do
                        attempt <- create (StepId step) step
                        answered <- act attempt (I.SubmitWhole expectedSentence)
                        (_,_,answeredRuntime) <- state answered
                        assertBool "Swedish description sentences retain their agreement across cue languages" (I.ready answeredRuntime)
                        finish answered
        withAppDb db $ \conn -> do
            [SQL.Only count] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
            assertEqual "Description assistance and completion create no review events" 0 count

checkCodes :: IO ()
checkCodes = do
    let codes :: (Eq a, Show a) => (a -> T.Text) -> (T.Text -> Either T.Text a) -> [(a,T.Text)] -> IO ()
        codes render parse entries = forM_ entries $ \(value,tag) -> do
            assertEqual "literal code" tag (render value)
            assertEqual "round trip" (Right value) (parse tag)
    codes J.slotText J.parseSlot [(I.SubjectSlot,"subject"),(I.AdjectiveSlot,"adjective")]
    codes J.ruleText J.parseRule [(I.FillSubject,"subject"),(I.FillAdjective,"adjective"),(I.CompleteSentence,"sentence")]
    codes J.observationText J.parseObservation
        [(I.WholeTargetMatched,"target-matched"),(I.WholeOtherInterpretations,"other-interpretations"),(I.WholeIncomplete,"incomplete"),
         (I.WholeUnrecognized,"unrecognized"),(I.WholeTreeLimit,"tree-limit"),(I.WholeTimeLimit,"time-limit"),(I.WholeCheckUnavailable,"check-unavailable")]
    codes matchSideText parseMatchSide [(MatchLeft,"left"),(MatchRight,"right")]
    codes classificationText (either (Left . T.pack) Right . parseEither parseClassification)
        [(Achieved,"achieved"),(AppropriateAlternative,"appropriate-alternative"),(Conflicting,"conflicting")]
    let enumCodes :: (Eq a, Show a, Enum a, Bounded a, Eq c, Show c) => (a -> c) -> [(a,c)] -> IO ()
        enumCodes render entries = do
            assertEqual "every value has a literal code" [minBound .. maxBound] (map fst entries)
            forM_ entries $ \(value,tag) -> do
                assertEqual "literal code" tag (render value)
                assertEqual "round trip" (Just value) (parseCode render tag)
    enumCodes J.hintLevelNumber [(I.HintOne,1),(I.HintTwo,2)]
    enumCodes matchFeedbackText [(MatchWaiting,"waiting"),(MatchCorrect,"correct"),(MatchIncorrect,"incorrect")]
    enumCodes productionOutcomeText [(ProductionAccepted,"accepted"),(ProductionAcceptedWithMarks,"accepted-with-marks"),(ProductionRetryRequired,"retry")]
    enumCodes retryReasonText [(DifferentAnswer,"different"),(UnfinishedAnswer,"unfinished"),(UnrecognizedAnswer,"unrecognized")]
    let tokens =
            [ (SubmitToken (SlotField I.SubjectSlot),"submit.subject"),(SubmitToken (SlotField I.AdjectiveSlot),"submit.adjective")
            , (SubmitToken WholeField,"submit.whole")
            , (HintToken I.FillSubject I.HintOne,"hint.subject.1"),(HintToken I.FillSubject I.HintTwo,"hint.subject.2")
            , (HintToken I.FillAdjective I.HintOne,"hint.adjective.1"),(HintToken I.FillAdjective I.HintTwo,"hint.adjective.2")
            , (ModelToken I.FillSubject,"model.subject"),(ModelToken I.FillAdjective,"model.adjective"),(RemainingToken,"model.remaining") ]
    assertEqual "every form action has a literal token" actionTokens (map fst tokens)
    forM_ tokens $ \(token,tag) -> do
        assertEqual "literal action token" tag (actionTokenText token)
        assertEqual "action token round trip" (Just token) (parseActionToken tag)
    assertEqual "answer field names" ["subject","adjective","whole"] (map answerFieldName answerFields)
    forM_ ["submit.sentence","hint.sentence.1","hint.subject.3","model.sentence","model.whole","submit"] $ \tag ->
        assertEqual "unknown action token" Nothing (parseActionToken tag)

checkFeedbackCodes :: IO ()
checkFeedbackCodes = do
    assertEqual "initial production state" "{\"draft\":\"\",\"feedback\":null,\"history\":[],\"revealed\":false}"
        (encodeJson (productionStateValue emptyProductionState))
    let graded answer outcome = ProductionState False answer [ProductionSubmission answer outcome]
        pending answer = ProductionState False answer []
        retry reason comparison = "{\"comparison\":" <> comparison <> ",\"kind\":\"retry\",\"reason\":\"" <> reason <> "\"}"
    forM_
        [ (graded "en räv" ProductionAccepted, ProductionCorrect,"{\"kind\":\"correct\"}")
        , (graded "en rav" ProductionAcceptedWithMarks, ProductionWithMarks,"{\"kind\":\"with-marks\"}")
        , (pending "", ProductionEmpty,"{\"kind\":\"empty\"}")
        , (pending "en", ProductionLimited,"{\"kind\":\"limited\"}")
        , (pending "en", ProductionCheckFailed,"{\"kind\":\"unavailable\"}")
        , (graded "ett hus" ProductionRetryRequired, ProductionRetry DifferentAnswer WholeModel,retry "different" "{\"kind\":\"model\"}")
        , (graded "rva" ProductionRetryRequired, ProductionRetry UnfinishedAnswer (ReplaceToken "rva" "rav"),retry "unfinished" "{\"expected\":\"rav\",\"input\":\"rva\",\"kind\":\"replace\"}")
        , (graded "räv" ProductionRetryRequired, ProductionRetry UnrecognizedAnswer (InsertToken "en"),retry "unrecognized" "{\"expected\":\"en\",\"kind\":\"insert\"}")
        , (graded "ett hus" ProductionRetryRequired, ProductionRetry DifferentAnswer (OmitToken "ett"),retry "different" "{\"input\":\"ett\",\"kind\":\"omit\"}") ] $ \(makeState,feedback,json) -> do
            let state = makeState (Just feedback)
                value = productionStateValue state
            saved <- right (parseEither (withObject "production state" (.: "feedback")) value)
            assertEqual "literal production feedback" json (encodeJson saved)
            assertEqual "production feedback round trip" (Right state) (readProductionState value)
    policy <- right (answerPolicy FoldedWords [("yes",Achieved),("sure",AppropriateAlternative),("no",Conflicting)] (Map.fromList
        [(Achieved,AuthoredFeedback "Right."),(AppropriateAlternative,AuthoredFeedback "Also right."),(Conflicting,AuthoredFeedback "The opposite.")]))
    let material = Material
            { materialInstruction = "Answer.", materialPrompt = Prose "Question", materialContext = [], materialHelp = Nothing
            , materialModel = Prose "yes", materialModelHelp = Nothing, materialAssessment = TypedRecall, materialPolicy = policy
            , materialChoices = [] }
        card = CommunicationCard (PhraseTask (LexicalItem "yes_Interj") TypedRecall) material
        initial = CommunicationExercise card (CommunicationState False Nothing Nothing)
        saved response feedback = CommunicationExercise card (CommunicationState False response (Just feedback))
        retryFor answer = maybe (fail "Missing prepared outcome") (pure . RetryAnswer) (answerOutcome material answer)
    alternative <- retryFor "sure"
    conflicting <- retryFor "no"
    forM_ [(Nothing,EmptyAnswer,"empty"),(Just "perhaps",UnknownAnswer,"unknown"),(Just "sure",alternative,"appropriate-alternative"),(Just "no",conflicting,"conflicting")] $
        \(response,feedback,code) -> do
            assertEqual "literal communication feedback" code (communicationFeedbackCode feedback)
            assertEqual "communication feedback round trip" (Right (saved response feedback)) (decodeExercise initial (exerciseStateValue (saved response feedback)))
    assertEqual "a retry code must match the saved response's outcome"
        (Left "Error in $: Saved feedback does not belong to the saved response")
        (decodeExercise initial (object ["revealed" .= False,"response" .= ("no" :: T.Text),"feedback" .= ("appropriate-alternative" :: T.Text)]))

checkSavedWholeAnswer :: IO ()
checkSavedWholeAnswer = do
    wire <- right (eitherDecodeStrict'
        "{\"records\":[{\"at\":\"2026-01-01T00:00:00.125Z\",\
        \\"learnerLanguage\":\"en\",\"event\":{\"tag\":\"whole-submitted\",\
        \\"answer\":\"Das Haus ist rot.\",\"observation\":\"target-matched\"}}]}")
    let expected = I.InteractionState [I.InteractionRecord (UTCTime (fromGregorian 2026 1 1) 0.125)
            English (I.SubmitWhole ("Das Haus ist rot.", I.WholeTargetMatched))]
    assertEqual "Saved whole answers retain the original text and observation" (Right expected) (parseEither J.parseState wire)
    assertEqual "Whole answers encode with the private record fields and observation label" wire (J.stateValue expected)

checkInteractionForm :: IO ()
checkInteractionForm = do
    forM_ ["+1","-0"," 1","1 ","(1)","0x10","１２","١","2147483648","18446744073709551617"] $ \raw ->
        assertEqual ("Invalid field accepted: " <> T.unpack raw) (Left BadInput) (boundedDecimal 2147483647 raw)
    assertEqual "maximum writing mistake count" (Right 2147483647) (boundedDecimal 2147483647 "2147483647")
    assertEqual "decimal permits leading zeroes" (Right 12) (boundedDecimal 100 "012")
    let decode draft = decodeInteractionForm
            [("stage", "solve"), ("revision", "3"), ("csrf", "token"),
             ("action", "model.remaining"), ("whole", draft)]
        decodeForm action = decodeInteractionForm [("stage", "solve"), ("revision", "3"), ("csrf", "token"), ("action", action)]
    assertEqual "Showing the remaining model accepts a bounded draft and selects only the requested action" (Right (3, I.DemonstrateRemaining)) (decode "unfinished")
    assertEqual "The byte limit also applies to an unsubmitted whole-answer draft"
        (Left DescriptionAnswerTooLong) (decode (T.replicate 65 "😀"))
    assertEqual "A hint must name a slot rule" (Left BadInput) (decodeForm "hint.sentence.1")
    assertEqual "A slot hint decodes its level" (Right (3, I.RevealHint I.FillSubject I.HintTwo)) (decodeForm "hint.subject.2")

descriptionPaths :: I.GeneratedInteraction -> IO ()
descriptionPaths generated = do
    let predication = I.interactionPredication generated
        start = I.initialRuntime generated
        record event = I.InteractionRecord (UTCTime (fromGregorian 2026 1 1) 0) English event
        apply runtime event = right (I.advanceEvent generated runtime (record event)) >>= maybe (fail "Expected a new record") pure
        subject = I.SubmitSlot I.SubjectSlot (I.predicationSubject predication)
        adjective = I.SubmitSlot I.AdjectiveSlot (I.predicationAdjective predication)
        whole = I.SubmitWhole (I.predicationSentence predication,I.WholeTargetMatched)
        hint = I.RevealHint I.FillSubject I.HintTwo
    forM_ [[subject,adjective],[adjective,subject],[subject,whole],[adjective,whole]] $ \events -> do
        completed <- foldM apply start events
        assertBool "Either slot order or a whole sentence completes the predication: ready" (I.ready completed)
        assertEqual "Either slot order or a whole sentence completes the predication: history" (map record events) (I.runtimeHistory completed)
    hinted <- apply start hint
    assertEqual "A repeated level-two hint adds no record" (Right Nothing) (I.advanceEvent generated hinted (record hint))
    limited <- foldM apply start (replicate 32 (I.SubmitSlot I.SubjectSlot (T.replicate 64 "🙂")))
    assertBool "The submission limit leaves room for a model" (not (I.actionAllowed generated limited subject))
    shown <- apply limited I.DemonstrateRemaining
    assertBool "The remaining model finishes a bounded history: ready" (I.ready shown)
    assertEqual "The remaining model finishes a bounded history: submissions" 32 (I.submissionCount shown)
    void (left (I.advanceEvent generated start (record (I.SubmitSlot I.SubjectSlot (T.replicate 65 "🙂"))))) -- Oversized UTF-8 learner input is rejected
    let escaped = "x" <> T.replicate 255 "\SOH"
        submit raw = I.SubmitWhole (raw,I.WholeOtherInterpretations)
        reserve runtime raw = I.admitAction generated runtime (I.SubmitWhole raw)
        fill runtime = case reserve runtime escaped of
            Right () -> apply runtime (submit escaped) >>= fill
            Left I.ShorterAnswerNeeded -> pure runtime
            other -> fail ("Expected room for a shorter answer, got " <> show other)
    almostFull <- fill start
    assertEqual "A short answer still fits" (Right ()) (reserve almostFull "x")
    assertEqual "An answer over the field bound is overlong even with room" (Left I.OverlongAnswer) (reserve start (T.replicate 257 "x"))
    assertEqual "A bounded answer without room needs to be shorter" (Left I.ShorterAnswerNeeded) (reserve almostFull escaped)
    let candidates = [T.take n escaped | n <- [256,255..1], reserve almostFull (T.take n escaped) == Right ()]
    lastAnswer <- case candidates of
        raw:_ -> apply almostFull (submit raw)
        [] -> fail "Missing admitted short answer"
    assertEqual "Escaped bytes exhaust storage before the count limit" (Just I.BytesExhausted)
        (I.submissionLimit (I.availableActions generated lastAnswer))
    helped <- foldM apply lastAnswer [I.RevealHint rule level | rule <- [I.FillSubject,I.FillAdjective], level <- [I.HintOne,I.HintTwo]]
    completed <- foldM apply helped [I.Demonstrate I.FillSubject,I.Demonstrate I.FillAdjective]
    assertBool "All four hints and both models fit after the final admitted answer: ready" (I.ready completed)
    assertBool "All four hints and both models fit after the final admitted answer: state size" (J.stateBytes (I.runtimeState completed) <= J.maxStateBytes)
