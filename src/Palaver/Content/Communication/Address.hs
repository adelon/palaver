module Palaver.Content.Communication.Address (
    AddresseeNumber (..), AddressConvention (..), AddressCase (..), AddressObjective (..), numberText,
    conventionText, addressSlots, addressRequests, prepareAddress, validateAddress, addressCaseValue,
) where

import Palaver.GF.Presentation (Presentation (..))
import Palaver.Content.Surface (capitalize, questionText)
import Palaver.Language (Language (..))
import Control.Monad (unless)
import Data.Aeson
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary
import Palaver.GF.Resources

data AddresseeNumber = OnePerson | SeveralPeople
    deriving stock (Eq, Ord, Show)
data AddressConvention = Familiar | Respectful
    deriving stock (Eq, Ord, Show)
data AddressCase = AddressCase AddresseeNumber AddressConvention Text
    deriving stock (Eq, Ord, Show)
data AddressObjective = ProduceAddress | RecognizeAddress
    deriving stock (Eq, Ord, Show)

addressTree :: AddressCase -> Text
addressTree (AddressCase number convention verb) = "AddressQuestion (Address " <> numberText number <> " " <> conventionText convention <> " " <> verb <> ")"
numberText :: AddresseeNumber -> Text
numberText OnePerson = "OnePerson"
numberText SeveralPeople = "SeveralPeople"
conventionText :: AddressConvention -> Text
conventionText Familiar = "Familiar"
conventionText Respectful = "Respectful"
addressSlots :: AddressCase -> [VocabId]
addressSlots (AddressCase _ _ verb) = [lexical verb]
addressRequests :: Language -> [Language] -> AddressCase -> Set GrammarRequest
addressRequests target cues selected = Set.fromList [GrammarRequest AddressGrammar (Natural language) (addressTree selected) | language <- target:cues]

data AddressCue = AddressEnglish | AddressGerman

supportedCue :: Language -> Either Text AddressCue
supportedCue English = Right AddressEnglish
supportedCue German = Right AddressGerman
supportedCue _ = Left "Unsupported address cue locale"

-- When the learner produces the address form: English "you" shows neither
-- number nor formality, so English cues get both hints. German du/ihr show
-- both, so German cues get a number hint only for Sie.
contextFor :: AddressCue -> AddressObjective -> AddressCase -> [MaterialPart]
contextFor cue objective (AddressCase number convention _) = case objective of
    RecognizeAddress -> [Prose count]
    ProduceAddress -> case cue of
        AddressEnglish -> [Prose count,Prose label]
        AddressGerman -> [Prose count | convention == Respectful]
  where
    count = case (cue,number) of
        (AddressGerman,OnePerson) -> "Du sprichst eine Person an."
        (AddressGerman,SeveralPeople) -> "Du sprichst mehrere Personen an."
        (AddressEnglish,OnePerson) -> "You are addressing one person."
        (AddressEnglish,SeveralPeople) -> "You are addressing several people."
    label = case convention of Familiar -> "Use familiar address."; Respectful -> "Use formal address."

data AddressCopy = AddressCopy
    { conventionLabel :: AddressConvention -> Text
    , agreementHelp :: AddresseeNumber -> Text
    , productionNote :: Text
    , recognitionHelp :: Text
    , produceInstruction :: Text
    , recognizeInstruction :: Text
    , correctAddress :: Text
    , otherAddress :: Text
    }

addressCopy :: AddressCue -> AddressCopy
addressCopy AddressEnglish = AddressCopy
    { conventionLabel = \convention -> case convention of Familiar -> "Familiar"; Respectful -> "Formal"
    , agreementHelp = \number -> case number of
        OnePerson -> "For one person, match the verb to tu or vous."
        SeveralPeople -> "For several people, use vous and the plural verb in both familiar and formal address."
    , productionNote = "The model uses rising intonation. Est-ce que and inversion also work. Rate yourself on the pronoun and verb form."
    , recognitionHelp = "Look at the pronoun and its verb form."
    , produceInstruction = "Ask in French using the given form of address."
    , recognizeInstruction = "Which form of address does this question use?"
    , correctAddress = "Correct form of address."
    , otherAddress = "This question uses the other form of address."
    }
addressCopy AddressGerman = AddressCopy
    { conventionLabel = \convention -> case convention of Familiar -> "Vertraut"; Respectful -> "Förmlich"
    , agreementHelp = \number -> case number of
        OnePerson -> "Bei einer Person richtet sich die Verbform nach tu oder vous."
        SeveralPeople -> "Für mehrere Personen steht vous mit der Pluralform, bei vertrauter wie bei förmlicher Anrede."
    , productionNote = "Die Musterantwort nutzt steigende Intonation. Auch est-ce que und Inversion sind möglich. Bewerte Anrede und Verbform."
    , recognitionHelp = "Achte auf das Pronomen und die dazugehörige Verbform."
    , produceInstruction = "Stelle die Frage auf Französisch mit der vorgegebenen Anrede."
    , recognizeInstruction = "Welche Anrede verwendet diese Frage?"
    , correctAddress = "Die Anrede stimmt."
    , otherAddress = "Diese Frage verwendet die andere Anrede."
    }

prepareAddress :: Registry -> Language -> Language -> AddressObjective -> AddressCase -> Assessment -> Either Text Material
prepareAddress registry target cue objective selected@(AddressCase number convention _) assessment = do
    unless (target == French) (Left "Unsupported address presentation")
    resolved <- supportedCue cue
    unless ((objective == RecognizeAddress && assessment == Recognition && number == OnePerson) ||
        (objective == ProduceAddress && assessment == MentalRecall)) (Left "Address tasks support only recognition for one person and self-rated production")
    let context = contextFor resolved objective selected
        copy = addressCopy resolved
    targetUtterance <- utterance target
    cueUtterance <- utterance cue
    case objective of
        ProduceAddress -> do
            forms <- preparedReferences registry (GrammarRequest AddressGrammar (Natural target) (addressTree selected))
            policy <- answerPolicy FoldedWords [(answer,Achieved) | answer <- forms]
                (Map.singleton Achieved (AuthoredFeedback (correctAddress copy)))
            pure Material
                { materialInstruction = produceInstruction copy
                , materialPrompt = Uttered cueUtterance, materialContext = context, materialHelp = Nothing
                , materialModel = Uttered targetUtterance, materialModelHelp = Just (agreementHelp copy number <> " " <> productionNote copy)
                , materialAssessment = assessment, materialPolicy = policy
                , materialChoices = []
                }
        RecognizeAddress -> do
            policy <- answerPolicy FoldedWords [(conventionText choice,if choice == convention then Achieved else Conflicting) | choice <- [Familiar,Respectful]]
                (Map.fromList [(Achieved,AuthoredFeedback (correctAddress copy)),(Conflicting,AuthoredFeedback (otherAddress copy))])
            pure Material
                { materialInstruction = recognizeInstruction copy
                , materialPrompt = Uttered targetUtterance, materialContext = context, materialHelp = Nothing
                , materialModel = Prose (conventionLabel copy convention), materialModelHelp = Just (recognitionHelp copy)
                , materialAssessment = Recognition, materialPolicy = policy
                , materialChoices = [(conventionText choice,conventionLabel copy choice) | choice <- [Familiar,Respectful]]
                }
  where
    utterance language = do
        surface <- preparedSurface registry (GrammarRequest AddressGrammar (Natural language) (addressTree selected))
        let question = maybe (capitalize surface) (questionText (Natural language)) (T.stripSuffix " ?" surface)
        pure (Utterance language question Nothing)

validateAddress :: Language -> AddressObjective -> AddressCase -> Material -> Either Text ()
validateAddress cue objective selected material = do
    resolved <- supportedCue cue
    let required = contextFor resolved objective selected
    unless (all (`elem` materialContext material) required) (Left "Address prompt is missing its number or formality hint")
    case objective of
        RecognizeAddress -> unless (materialContext material == required && materialHelp material == Nothing)
            (Left "Address recognition must not reveal the form of address in its context or help")
        ProduceAddress -> pure ()

addressCaseValue :: AddressCase -> Value
addressCaseValue (AddressCase number convention verb) = object ["number" .= numberText number,"convention" .= conventionText convention,"verb" .= verb]
