{-# LANGUAGE DeriveAnyClass #-}

module Palaver.Interaction.Types (
    SlotId (..), RuleId (..), HintLevel (..), Material (..),
    InteractionContext (..), Witness (..), PreparedPredication (..), GeneratedInteraction (..), Action (..),
    WholeObservation (..), InteractionRecord (..), InteractionState (..),
    MaterialBlock (..), blockRole, blockText, blockExpr, Actor (..), RuleApplication (..), TraceEntry (..), Runtime (..), Availability (..), SubmissionLimit (..),
    slotRule, interactionSemanticsRevision,
) where

import Palaver.Language (Language)
import Palaver.Copy (DescriptionMessage, descriptionText)
import Data.Aeson (ToJSON)
import GHC.Generics (Generic)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Palaver.Content.Id (CourseId, LessonId)
import Data.Text (Text)
import Data.Time (UTCTime)
import Palaver.GF.Types (ConcreteName, GFExpr)

data SlotId = SubjectSlot | AdjectiveSlot
    deriving stock (Eq, Ord, Show, Enum, Bounded)
data RuleId = FillSubject | FillAdjective | CompleteSentence
    deriving stock (Eq, Ord, Show, Enum, Bounded)
data HintLevel = HintOne | HintTwo deriving stock (Eq, Ord, Show, Enum, Bounded)
data Material = Prose !DescriptionMessage | TargetMeaning | TargetSentence | TargetSlot !SlotId | DictionaryCue | OtherContextExamples
    deriving stock (Eq, Show)

data InteractionContext = InteractionContext
    { contextCourse :: !CourseId
    , contextLesson :: !LessonId
    , contextTargetLanguage :: !Language
    , contextLearnerLanguage :: !Language
    , contextTargetConcrete :: !ConcreteName
    } deriving stock (Eq, Show)
data Witness = Witness
    { witnessExpr :: !GFExpr
    , witnessSentence :: !Text
    , witnessAdjective :: !Text
    , witnessCue :: !Text
    } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)
data PreparedPredication = PreparedPredication
    { predicationExpr :: !GFExpr
    , predicationMeaning :: !Text
    , predicationSentence :: !Text
    , predicationSubject :: !Text
    , predicationAdjective :: !Text
    , predicationCue :: !Text
    , predicationWitnesses :: ![Witness]
    } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)
data GeneratedInteraction = GeneratedInteraction
    { interactionContext :: !InteractionContext
    , interactionPredication :: !PreparedPredication
    } deriving stock (Eq, Show)

data Action whole
    = SubmitSlot !SlotId !Text | SubmitWhole !whole
    | RevealHint !RuleId !HintLevel | Demonstrate !RuleId | DemonstrateRemaining
    deriving stock (Eq, Show, Functor, Foldable, Traversable)
data WholeObservation = WholeTargetMatched | WholeOtherInterpretations | WholeIncomplete | WholeUnrecognized
    | WholeTreeLimit | WholeTimeLimit | WholeCheckUnavailable
    deriving stock (Eq, Show, Bounded, Enum)
data InteractionRecord = InteractionRecord
    { recordAt :: !UTCTime, recordLanguage :: !Language
    , recordEvent :: !(Action (Text, WholeObservation)) }
    deriving stock (Eq, Show)
newtype InteractionState = InteractionState {interactionRecords :: [InteractionRecord]}
    deriving stock (Eq, Show)

data MaterialBlock = MaterialBlock !Text !Text !(Maybe GFExpr) | LocalizedBlock !Text !DescriptionMessage
    deriving stock (Eq, Show)
blockRole :: MaterialBlock -> Text
blockRole (MaterialBlock role _ _) = role
blockRole (LocalizedBlock role _) = role

blockText :: Language -> MaterialBlock -> Text
blockText _ (MaterialBlock _ text _) = text
blockText cue (LocalizedBlock _ message) = descriptionText cue message

blockExpr :: MaterialBlock -> Maybe GFExpr
blockExpr (MaterialBlock _ _ tree) = tree
blockExpr LocalizedBlock{} = Nothing

data Actor = Learner | Tutor deriving stock (Eq, Show)
data RuleApplication = RuleApplication
    { applicationRule :: !RuleId, applicationActor :: !Actor }
    deriving stock (Eq, Show)
data TraceEntry = TraceEntry
    { traceOutcome :: !Text
    , traceApplications :: ![RuleApplication]
    , traceSupport :: ![MaterialBlock]
    , traceWorkspace :: !(Set SlotId)
    } deriving stock (Eq, Show)
data Runtime = Runtime
    { runtimeWorkspace :: !(Set SlotId)
    , runtimeHints :: !(Map RuleId HintLevel)
    , runtimeModels :: ![RuleId]
    , runtimeHistory :: ![InteractionRecord]
    , runtimeTrace :: ![TraceEntry]
    , runtimeDisclosures :: ![MaterialBlock]
    , runtimeFeedback :: ![MaterialBlock]
    } deriving stock (Eq, Show)
data SubmissionLimit = CountExhausted | BytesExhausted deriving stock (Eq, Show)

data Availability = Availability
    { answerRules :: ![RuleId]
    , hintActions :: ![(RuleId, HintLevel)]
    , modelRules :: ![RuleId]
    , remainingAvailable :: !Bool
    , submissionLimit :: !(Maybe SubmissionLimit)
    } deriving stock (Eq, Show)
slotRule :: SlotId -> RuleId
slotRule SubjectSlot = FillSubject
slotRule AdjectiveSlot = FillAdjective

interactionSemanticsRevision :: Int
interactionSemanticsRevision = 1
