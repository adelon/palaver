module Palaver.Content.Communication (
    CommunicationTask (..), CaseRecipe (..), communicationAssessment, communicationSlots,
    demonstratedVocabulary, communicationRequests, recipeCases, slotsAllowed, caseEligible,
    prepareCommunication, validateCommunication, communicationValue, responseObjectiveText,
    recipeValue, communicationSkill,
) where

import Palaver.Language (Language)
import Control.Monad (unless)
import Data.Aeson
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication.Address
import Palaver.Content.Communication.Everyday (prepareEveryday)
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.Content.Communication.Phrase
import Palaver.Content.Communication.Response
import Palaver.Content.Vocabulary
import Palaver.GF.Resources

data CommunicationTask
    = ResponseTask ResponseObjective ResponseCase Assessment
    | AddressTask AddressObjective AddressCase Assessment
    | EverydayTask EverydayCase Assessment
    | PhraseTask VocabId Assessment
    deriving stock (Eq, Ord, Show)
data CaseRecipe
    = ResponseCases ResponseObjective ResponseSchema [Text] Assessment
    | AddressCases AddresseeNumber [AddressConvention] [Text]
    | EverydayCases [EverydayCase] Assessment
    deriving stock (Eq, Show)

communicationAssessment :: CommunicationTask -> Assessment
communicationAssessment (ResponseTask _ _ assessment) = assessment
communicationAssessment (AddressTask _ _ assessment) = assessment
communicationAssessment (EverydayTask _ assessment) = assessment
communicationAssessment (PhraseTask _ assessment) = assessment
communicationSlots :: CommunicationTask -> [VocabId]
communicationSlots (ResponseTask objective selected _) = responseSlots objective selected
communicationSlots (AddressTask _ selected _) = addressSlots selected
communicationSlots (EverydayTask selected _) = everydayVocabulary selected
communicationSlots (PhraseTask item _) = [item]

-- An availability reply may leave out the drink named in the question, so
-- answering it doesn't show that the learner knows the word.
demonstratedVocabulary :: CommunicationTask -> [VocabId]
demonstratedVocabulary (EverydayTask ReplyAvailability{} _) = []
demonstratedVocabulary task = communicationSlots task

communicationRequests :: Language -> [Language] -> CommunicationTask -> Set GrammarRequest
communicationRequests target cues (ResponseTask objective selected _) = responseRequests target cues objective selected
communicationRequests target cues (AddressTask _ selected _) = addressRequests target cues selected
communicationRequests target cues (EverydayTask selected _) = everydayRequests target cues selected
communicationRequests _ _ PhraseTask{} = Set.empty

recipeCases :: CaseRecipe -> Either Text [CommunicationTask]
recipeCases recipe = do
    let cases = case recipe of
            ResponseCases objective schema items mode -> [ResponseTask objective (ResponseCase schema item) mode | item <- items]
            AddressCases number conventions verbs -> [AddressTask ProduceAddress (AddressCase number convention verb) MentalRecall | verb <- verbs, convention <- conventions]
            EverydayCases selected mode -> [EverydayTask item mode | item <- selected]
    unless (not (null cases) && length cases <= 64 && length cases == length (nub cases)) (Left "A case recipe needs 1–64 distinct cases")
    unless (all ((/= Study) . communicationAssessment) cases) (Left "Study presentations cannot be scheduled for review")
    pure cases

slotsAllowed :: Maybe (Set VocabId) -> [VocabId] -> Bool
slotsAllowed Nothing _ = True
slotsAllowed (Just selected) slots = not (null slots) && all (`Set.member` selected) slots
caseEligible :: Set VocabId -> Maybe (Set VocabId) -> CommunicationTask -> Bool
caseEligible introduced selection task = all (`Set.member` introduced) slots && slotsAllowed selection slots
  where slots = communicationSlots task

prepareCommunication :: Registry -> Map VocabId StudyItem -> Language -> [Language] -> CommunicationTask -> Either Text (Map Language Material)
prepareCommunication registry vocabulary target cues task = Map.fromList <$> traverse prepare cues
  where
    prepare cue = do
        material <- case task of
            ResponseTask objective selected assessment -> prepareResponse registry target cue objective selected assessment
            AddressTask objective selected assessment -> prepareAddress registry target cue objective selected assessment
            EverydayTask selected assessment -> prepareEveryday registry target cue selected assessment
            PhraseTask item assessment -> preparePhrase vocabulary target cue item assessment
        validateCommunication cue task material
        pure (cue,material)

validateCommunication :: Language -> CommunicationTask -> Material -> Either Text ()
validateCommunication cue task material = case task of
    ResponseTask{} -> validateResponse material
    AddressTask objective selected _ -> validateAddress cue objective selected material
    PhraseTask{} -> requireAchievedModel "phrase"
    EverydayTask{} -> requireAchievedModel "everyday"
  where
    requireAchievedModel domain = unless (classifyAnswer material (partText (materialModel material)) == Just Achieved)
        (Left ("The " <> domain <> " model must be classified as Achieved"))

communicationValue :: CommunicationTask -> Value
communicationValue task = object (case task of
    ResponseTask objective selected assessment -> ["domain" .= ("response" :: Text),"objective" .= responseObjectiveText objective,"case" .= responseCaseValue selected,"assessment" .= assessmentText assessment]
    AddressTask objective selected assessment -> ["domain" .= ("address" :: Text),"objective" .= addressObjectiveText objective,"case" .= addressCaseValue selected,"assessment" .= assessmentText assessment]
    EverydayTask selected assessment -> ["domain" .= ("everyday" :: Text),"case" .= selected,"assessment" .= assessmentText assessment]
    PhraseTask item assessment -> ["domain" .= ("phrase" :: Text),"item" .= vocabKey item,"assessment" .= assessmentText assessment])
responseObjectiveText :: ResponseObjective -> Text
responseObjectiveText (ContextualReply Affirmative) = "affirmative-reply"
responseObjectiveText (ContextualReply Negative) = "negative-reply"
responseObjectiveText ShortEcho = "short-echo"
addressObjectiveText :: AddressObjective -> Text
addressObjectiveText ProduceAddress = "produce-address"
addressObjectiveText RecognizeAddress = "recognize-address"
recipeValue :: CaseRecipe -> Value
recipeValue recipe = case recipe of
    ResponseCases objective schema items assessment -> object
        ["domain" .= ("response" :: Text),"objective" .= responseObjectiveText objective,"schema" .= schemaText schema,"items" .= items,"assessment" .= assessmentText assessment]
    AddressCases number conventions verbs -> object
        ["domain" .= ("address" :: Text),"number" .= numberText number,"conventions" .= map conventionText conventions,"verbs" .= verbs]
    EverydayCases selected assessment -> object
        ["domain" .= ("everyday" :: Text),"cases" .= selected,"assessment" .= assessmentText assessment]

communicationSkill :: CommunicationTask -> Text
communicationSkill (ResponseTask (ContextualReply polarity) _ _) = responseObjectiveText (ContextualReply polarity)
communicationSkill (ResponseTask ShortEcho (ResponseCase schema _) _) = "echo-" <> T.toLower (schemaText schema)
communicationSkill AddressTask{} = "address"
communicationSkill (EverydayTask selected _) = everydaySkill selected
communicationSkill (PhraseTask item _) = "phrase:" <> vocabKey item
