module Palaver.Interaction.Json (
    stateValue, parseState, stateBytes, recordBytes, maxStateBytes, maxStateRecords, observationText, millisecondTime, traceValue,
    slotText, ruleText, hintLevelNumber, parseSlot, parseObservation, parseRule, interactionSemanticsRevision,
) where

import Control.Monad (unless)
import Data.Aeson ((.=), (.:), Value (..), object, withObject)
import Data.Aeson qualified as A
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser)
import Data.ByteString qualified as BS
import Palaver.Json (jsonBytes)
import Data.List (sort)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), diffTimeToPicoseconds, picosecondsToDiffTime, defaultTimeLocale, formatTime, parseTimeM)
import Palaver.GF.Types (GFExpr (..), ConcreteName (..))
import Palaver.Interaction.Material
import Palaver.Language (Language)
import Palaver.Copy (descriptionText)
import Palaver.Types.Code (decodeCode, parseCode)
import Palaver.Interaction.Types
import Data.Aeson.Types (Pair)

stateValue :: InteractionState -> Value
stateValue (InteractionState records) = object ["records" .= map recordValue records]

stateBytes :: InteractionState -> Int
stateBytes = BS.length . jsonBytes . stateValue

recordBytes :: InteractionRecord -> Int
recordBytes = BS.length . jsonBytes . recordValue

maxStateBytes :: Int
maxStateBytes = 30000

maxStateRecords :: Int
maxStateRecords = 47

exactFields :: [Key] -> A.Object -> Parser ()
exactFields keys obj = unless (sort keys == sort (KM.keys obj)) (fail "Unexpected or missing interaction fields")

parseState :: Value -> Parser InteractionState
parseState = withObject "InteractionState" $ \obj -> do
    exactFields ["records"] obj
    values <- obj .: "records"
    unless (length values <= maxStateRecords) (fail "Too many interaction records")
    InteractionState <$> traverse parseRecord values

millisecondTime :: UTCTime -> UTCTime
millisecondTime (UTCTime day time) = UTCTime day (picosecondsToDiffTime (picos - picos `mod` 1000000000))
  where picos = diffTimeToPicoseconds time

timestamp :: UTCTime -> Text
timestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%3QZ"

recordFields :: InteractionRecord -> [Pair]
recordFields record =
    [ "at" .= timestamp (recordAt record)
    , "learnerLanguage" .= recordLanguage record
    , "event" .= eventValue (recordEvent record) ]

recordValue :: InteractionRecord -> Value
recordValue = object . recordFields

traceRecord :: InteractionRecord -> Value
traceRecord record = object (("stage" .= ("solve" :: Text)) : recordFields record)

parseRecord :: Value -> Parser InteractionRecord
parseRecord = withObject "InteractionRecord" $ \obj -> do
    exactFields ["at", "learnerLanguage", "event"] obj
    at <- obj .: "at"
    time <- maybe (fail "Invalid interaction timestamp") pure (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack at))
    unless (T.length at == 24 && timestamp time == at) (fail "Timestamp must have millisecond precision")
    language <- obj .: "learnerLanguage"
    event <- obj .: "event" >>= parseEvent
    pure (InteractionRecord time language event)

slotText :: SlotId -> Text
slotText SubjectSlot = "subject"
slotText AdjectiveSlot = "adjective"
ruleText :: RuleId -> Text
ruleText FillSubject = "subject"
ruleText FillAdjective = "adjective"
ruleText CompleteSentence = "sentence"
parseSlot :: Text -> Either Text SlotId
parseSlot = maybe (Left "Unknown slot") Right . parseCode slotText
parseRule :: Text -> Either Text RuleId
parseRule = maybe (Left "Unknown rule") Right . parseCode ruleText
hintLevelNumber :: HintLevel -> Int
hintLevelNumber HintOne = 1
hintLevelNumber HintTwo = 2

observationText :: WholeObservation -> Text
observationText WholeTargetMatched = "target-matched"
observationText WholeOtherInterpretations = "other-interpretations"
observationText WholeIncomplete = "incomplete"
observationText WholeUnrecognized = "unrecognized"
observationText WholeTimeLimit = "time-limit"
observationText WholeTreeLimit = "tree-limit"
observationText WholeCheckUnavailable = "check-unavailable"

parseObservation :: Text -> Either Text WholeObservation
parseObservation = maybe (Left "Unknown whole observation") Right . parseCode observationText

eventValue :: Action (Text, WholeObservation) -> Value
eventValue event = case event of
    SubmitSlot slot raw -> tagged "slot-submitted" ["slot" .= slotText slot, "answer" .= raw]
    SubmitWhole (raw, observation) -> tagged "whole-submitted" ["answer" .= raw, "observation" .= observationText observation]
    RevealHint rule level -> tagged "hint-revealed" ["rule" .= ruleText rule, "level" .= hintLevelNumber level]
    Demonstrate rule -> tagged "rule-demonstrated" ["rule" .= ruleText rule]
    DemonstrateRemaining -> tagged "remaining-demonstrated" []
  where tagged tag fields = object (("tag" .= (tag :: Text)) : fields)

parseEvent :: Value -> Parser (Action (Text, WholeObservation))
parseEvent = withObject "InteractionEvent" $ \obj -> do
    tag <- obj .: "tag"
    let fields keys = exactFields ("tag" : keys) obj
        decode parser key = obj .: key >>= either (fail . T.unpack) pure . parser
        slotActionRule = do
            rule <- decode parseRule "rule"
            unless (rule /= CompleteSentence) (fail "Expected a slot rule")
            pure rule
    case tag :: Text of
        "slot-submitted" -> fields ["slot", "answer"] >> (SubmitSlot <$> decode parseSlot "slot" <*> obj .: "answer")
        "whole-submitted" -> do
            fields ["answer", "observation"]
            raw <- obj .: "answer"
            SubmitWhole . (raw,) <$> decode parseObservation "observation"
        "hint-revealed" -> do
            fields ["rule", "level"]
            RevealHint <$> slotActionRule <*> (obj .: "level" >>= decodeCode "hint level" hintLevelNumber)
        "rule-demonstrated" -> fields ["rule"] >> (Demonstrate <$> slotActionRule)
        "remaining-demonstrated" -> fields [] >> pure DemonstrateRemaining
        _ -> fail "Unknown interaction event"

specValue :: GeneratedInteraction -> Value
specValue generated = object
    [ "contexts" .= map witnessExpr (predicationWitnesses (interactionPredication generated))
    , "stages" .= [stage] ]
  where
    cue = contextLearnerLanguage (interactionContext generated)
    slots = [FillSubject,FillAdjective]
    stage = object
        [ "id" .= ("solve" :: Text), "kind" .= ("complete-predication" :: Text)
        , "strategy" .= alternative sentence
            (alternative (follow FillSubject FillAdjective) (follow FillAdjective FillSubject))
        , "before" .= ([] :: [Value]), "after" .= ([] :: [Value]), "labels" .= ([] :: [Value])
        , "assistance" .= object
            [ "learnerAnswers" .= True, "directModels" .= map ruleText slots
            , "modelPreference" .= map ruleText (slots <> [CompleteSentence])
            , "hints" .= [object ["rule" .= ruleText rule,
                  "one" .= materialsValue cue (hintMaterials generated rule HintOne),
                  "two" .= materialsValue cue (extraHintMaterials rule)] | rule <- slots]
            , "modelExplanations" .= [object ["rule" .= ruleText rule,
                  "materials" .= materialsValue cue (modelMaterials generated rule)] | rule <- slots <> [CompleteSentence]] ] ]
    step rule = object ["step" .= ruleText rule]
    sentence = step CompleteSentence
    alternative a b = object ["or" .= [a,b]]
    follow first second = object ["then" .= [step first,alternative sentence (step second)]]

materialsValue :: Language -> [Material] -> [Value]
materialsValue cue = map $ \m -> case m of
    Prose message -> object ["prose" .= descriptionText cue message]
    TargetMeaning -> String "target-meaning"
    TargetSentence -> String "target-sentence"
    TargetSlot slot -> object ["target-slot" .= slotText slot]
    DictionaryCue -> String "dictionary-cue"
    OtherContextExamples -> String "other-context-examples"

blockValue :: Language -> MaterialBlock -> Value
blockValue cue block = object ["kind" .= blockRole block, "text" .= blockText cue block, "expression" .= fmap unGFExpr (blockExpr block)]

traceValue :: GeneratedInteraction -> Runtime -> Value
traceValue generated runtime = object
    [ "course" .= contextCourse (interactionContext generated)
    , "lesson" .= contextLesson (interactionContext generated)
    , "scaffolds" .= [object ["stage" .= ("solve" :: Text), "materials" .= map (blockValue cue) (stagePresentation generated)]]
    , "recipe" .= specValue generated
    , "target" .= unGFExpr (predicationExpr p), "model" .= predicationSentence p
    , "concrete" .= unConcreteName (contextTargetConcrete (interactionContext generated))
    , "interactionSemanticsRevision" .= interactionSemanticsRevision
    , "records" .= [object ["sequence" .= i, "record" .= traceRecord r] | (i,r) <- zip [0 :: Int ..] (runtimeHistory runtime)]
    , "trace" .= [object ["sequence" .= i, "outcome" .= traceOutcome entry
        , "supportPreviouslyMadeAvailable" .= map (blockValue cue) (traceSupport entry)
        , "applications" .= [object ["rule" .= ruleText (applicationRule a), "actor" .= actorText (applicationActor a), "labelPaths" .= ([[]] :: [[Text]])] | a <- traceApplications entry]
        , "workspace" .= workspaceValue (traceWorkspace entry)] | (i,entry) <- zip [0 :: Int ..] (runtimeTrace runtime)] ]
  where
    cue = contextLearnerLanguage (interactionContext generated)
    p = interactionPredication generated
    actorText Learner = "learner" :: Text
    actorText Tutor = "tutor"
    workspaceValue slots = object ["confirmedSlots" .= map slotText (Set.toAscList slots)]
