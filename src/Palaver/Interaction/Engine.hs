module Palaver.Interaction.Engine (
    initialRuntime, ready,
    availableActions, actionAllowed, admitAction, AdmissionFailure (..), replayInteraction, advanceEvent,
    submissionCount, maxSubmissions, revision, runtimeState, isSubmission,
) where

import Control.Monad (foldM)
import Data.List (find, maximumBy, nub)
import Data.Ord (comparing)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Copy
import Palaver.Interaction.Json (stateBytes, recordBytes, maxStateBytes, maxStateRecords, observationText)
import Palaver.Interaction.Material
import Palaver.Interaction.Predication
import Palaver.Interaction.Types

initialRuntime :: GeneratedInteraction -> Runtime
initialRuntime generated = Runtime Set.empty Map.empty [] [] [] (stagePresentation generated) []

ready :: Runtime -> Bool
ready = (== Set.fromList [SubjectSlot,AdjectiveSlot]) . runtimeWorkspace

revision :: Runtime -> Int
revision = length . runtimeHistory

runtimeState :: Runtime -> InteractionState
runtimeState = InteractionState . runtimeHistory

isSubmission :: Action whole -> Bool
isSubmission (SubmitSlot _ _) = True
isSubmission (SubmitWhole _) = True
isSubmission _ = False

submissionCount :: Runtime -> Int
submissionCount = length . filter (isSubmission . recordEvent) . runtimeHistory

maxSubmissions :: Int
maxSubmissions = 32

-- Submissions stop short of the absolute ceiling. The reserve holds every
-- remaining hint and model, so a learner can always finish.
submissionByteLimit :: Int
submissionByteLimit = maxStateBytes - finishingReserve
  where finishingReserve = 4096

-- Every canonical timestamp occupies 24 ASCII bytes. Reserve the longest
-- observation before the recognizer runs, including JSON escaping of the answer.
candidateBytes :: GeneratedInteraction -> Action Text -> Int
candidateBytes generated action = recordBytes (InteractionRecord stamp cue (fmap (,largest) action))
  where
    cue = contextLearnerLanguage (interactionContext generated)
    stamp = UTCTime (fromGregorian 2000 1 1) 0
    largest = maximumBy (comparing (T.length . observationText)) [minBound .. maxBound]

submissionRoom :: Runtime -> Int
submissionRoom runtime = submissionByteLimit - stateBytes (runtimeState runtime) - comma
  where comma = if null (runtimeHistory runtime) then 0 else 1

availableActions :: GeneratedInteraction -> Runtime -> Availability
availableActions generated runtime
    | ready runtime = Availability [] [] [] False Nothing
    | otherwise = Availability
        { answerRules = answers
        , hintActions = [(rule,level) | rule <- slots, level <- [HintOne,HintTwo], maybe True (< level) (Map.lookup rule (runtimeHints runtime))]
        , modelRules = slots, remainingAvailable = True, submissionLimit = limit }
  where
    slots = map slotRule (remainingSlots runtime)
    room = submissionRoom runtime
    exhausted = submissionCount runtime >= maxSubmissions
    candidates = (CompleteSentence,SubmitWhole "x") : [(slotRule slot,SubmitSlot slot "x") | slot <- remainingSlots runtime]
    answers = [rule | not exhausted, (rule,action) <- candidates, candidateBytes generated action <= room]
    limit | exhausted = Just CountExhausted
          | null answers = Just BytesExhausted
          | otherwise = Nothing

-- An overlong answer exceeds the field bound. A shorter answer is needed when
-- a bounded answer does not fit the remaining history.
data AdmissionFailure = BlankAnswer | OverlongAnswer | UnavailableAction | ShorterAnswerNeeded deriving stock (Eq, Show)

admitAction :: GeneratedInteraction -> Runtime -> Action Text -> Either AdmissionFailure ()
admitAction generated runtime action
    | not (actionAllowed generated runtime action) = Left UnavailableAction
    | otherwise = case action of
        SubmitSlot _ raw -> check normalizeSlot raw
        SubmitWhole raw -> check normalizeWhole raw
        _ -> Right ()
  where
    check normal raw
        | T.null (normal raw) = Left BlankAnswer
        | not (textWithinBounds raw) = Left OverlongAnswer
        | candidateBytes generated action > submissionRoom runtime = Left ShorterAnswerNeeded
        | otherwise = Right ()

remainingSlots :: Runtime -> [SlotId]
remainingSlots runtime = filter (`Set.notMember` runtimeWorkspace runtime) [SubjectSlot,AdjectiveSlot]

actionAllowed :: GeneratedInteraction -> Runtime -> Action whole -> Bool
actionAllowed generated runtime action = case action of
    SubmitSlot slot _ -> slotRule slot `elem` answerRules actions
    SubmitWhole _ -> CompleteSentence `elem` answerRules actions
    RevealHint rule level -> (rule,level) `elem` hintActions actions ||
        (rule `elem` modelRules actions && maybe False (>= level) (Map.lookup rule (runtimeHints runtime)))
    Demonstrate rule -> rule `elem` modelRules actions
    DemonstrateRemaining -> remainingAvailable actions
  where actions = availableActions generated runtime

replayInteraction :: GeneratedInteraction -> InteractionState -> Either Text Runtime
replayInteraction generated (InteractionState records) = foldM step (initialRuntime generated) records
  where
    step runtime record =
        advanceEvent generated runtime record >>= maybe (Left "Persisted interaction no-op") Right

advanceEvent :: GeneratedInteraction -> Runtime -> InteractionRecord -> Either Text (Maybe Runtime)
advanceEvent generated before record = do
    require (recordLanguage record == contextLearnerLanguage (interactionContext generated)) "Unsupported record language"
    require (not (ready before)) "Record after final completion"
    let action = recordEvent record
    require (admitAction generated before (fmap fst action) == Right ()) "Unavailable or invalid interaction action"
    let p = interactionPredication generated
        feedback message = [LocalizedBlock "feedback" message]
        noApplications text = Right (before, [], feedback text)
    if isNoOp before action
        then Right Nothing
        else do
            (changed, applications, blocks) <- case action of
                SubmitSlot slot raw -> do
                    if normalizeSlot raw == normalizeSlot (expectedSlot p slot)
                        then success Learner (slotRule slot) before (feedback FormFits)
                        else case find ((== normalizeSlot raw) . normalizeSlot . witnessAdjective) (otherWitnesses p) of
                            Just witness | slot == AdjectiveSlot -> Right (before, [], feedback CompareSubjects <> [MaterialBlock "comparison-cue" (witnessCue witness) (Just (witnessExpr witness)), MaterialBlock "comparison" (witnessSentence witness) (Just (witnessExpr witness))])
                            _ -> noApplications ReviseForm
                SubmitWhole (_, observation) -> case observation of
                        WholeTargetMatched -> success Learner CompleteSentence before (feedback SentenceRecognized)
                        WholeOtherInterpretations -> noApplications DifferentInterpretation
                        WholeIncomplete -> noApplications IncompleteSentence
                        WholeUnrecognized -> noApplications UnrecognizedSentence
                        WholeTreeLimit -> noApplications SentenceCheckLimited
                        WholeTimeLimit -> noApplications SentenceCheckLimited
                        WholeCheckUnavailable -> noApplications SentenceCheckUnavailable
                RevealHint rule level -> Right (before{runtimeHints = Map.insert rule level (runtimeHints before)}, [],
                    interpretMaterials generated (hintMaterials generated rule level))
                Demonstrate rule -> demonstrate rule before
                DemonstrateRemaining -> remaining before [] []
            let confirmed = concatMap applicationDisclosure applications
                result = changed
                    { runtimeHistory = runtimeHistory before <> [record]
                    , runtimeTrace = runtimeTrace before <> [TraceEntry (outcome action applications) applications (runtimeDisclosures before) (runtimeWorkspace changed)]
                    , runtimeDisclosures = nub (runtimeDisclosures changed <> confirmed <> blocks)
                    , runtimeFeedback = blocks }
                bytes = stateBytes (runtimeState result)
            require (revision result <= maxStateRecords) "Description history exceeds its record limit"
            require (bytes <= if isSubmission action then submissionByteLimit else maxStateBytes) "Description history exceeds its byte limit"
            Right (Just result)
  where
    require ok message = if ok then Right () else Left message
    success actor rule runtime blocks = do
        let solved = runtimeWorkspace runtime
            changed = case rule of
                FillSubject -> Set.insert SubjectSlot solved
                FillAdjective -> Set.insert AdjectiveSlot solved
                CompleteSentence -> Set.fromList [SubjectSlot,AdjectiveSlot]
        require (changed /= solved) "Rule is already complete"
        pure (runtime{runtimeWorkspace=changed}, [RuleApplication rule actor], blocks)
    demonstrate rule runtime = do
        (result,apps,blocks) <- success Tutor rule runtime (interpretMaterials generated (modelMaterials generated rule))
        pure (result{runtimeModels=runtimeModels result <> [rule]},apps,blocks)
    remaining runtime apps blocks = case remainingSlots runtime of
        [] -> Right (runtime,apps,blocks)
        slot:_ -> do
            (next,stepApps,stepBlocks) <- demonstrate (slotRule slot) runtime
            remaining next (apps <> stepApps) (blocks <> stepBlocks)
    applicationDisclosure application = interpretMaterial generated $ case applicationRule application of
        FillSubject -> TargetSlot SubjectSlot
        FillAdjective -> TargetSlot AdjectiveSlot
        CompleteSentence -> TargetSentence

isNoOp :: Runtime -> Action whole -> Bool
isNoOp runtime (RevealHint rule level) = maybe False (>= level) (Map.lookup rule (runtimeHints runtime))
isNoOp _ _ = False

outcome :: Action whole -> [RuleApplication] -> Text
outcome event applications = case event of
    SubmitSlot _ _ -> if null applications then "revise-slot" else "accepted-slot"
    SubmitWhole _ -> if null applications then "revise-sentence" else "target-recognized"
    RevealHint _ _ -> "hint-made-available"
    Demonstrate _ -> "step-demonstrated"
    DemonstrateRemaining -> "remaining-solution-demonstrated"
