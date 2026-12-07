module Palaver.Content.Communication.Phrase (preparePhrase) where

import Palaver.Language (Language (..))
import Control.Monad (unless)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary

-- The intent note in the context tells apart phrases whose translations can
-- coincide, such as an apology and an attention getter.
preparePhrase :: Map VocabId StudyItem -> Language -> Language -> VocabId -> Assessment -> Either Text Material
preparePhrase vocabulary target cue key assessment = do
    item <- maybe (Left "Unknown phrase assessment") Right (Map.lookup key vocabulary)
    unless (itemCategory item == "BasicPhrase") (Left "Phrase assessment requires a fixed expression")
    unless (assessment == TypedRecall) (Left "Phrase assessment requires typed recall")
    prompt <- referenceFor cue item
    answers <- maybe (Left "Missing phrase answers") Right (Map.lookup target (itemReferences item))
    let normalization = phraseNormalization target
        instruction = phraseCopy cue
    -- Other phrases' forms aren't marked Conflicting: apologies, attention
    -- getters and greetings overlap in use.
    policy <- answerPolicy normalization (map (,Achieved) answers) (Map.singleton Achieved (Acknowledgement cue))
    pure Material
        { materialInstruction = instruction, materialPrompt = Uttered (Utterance cue prompt Nothing)
        , materialContext = maybe [] (pure . Prose) (Map.lookup cue (itemIntent item)), materialHelp = Nothing
        , materialModel = Uttered (Utterance target (itemStudyForm item) (itemPronunciation item))
        , materialModelHelp = Nothing, materialAssessment = assessment, materialPolicy = policy
        , materialChoices = []
        }

phraseCopy :: Language -> Text
phraseCopy cue = case cue of
    German -> "Schreibe den Ausdruck."
    Swedish -> "Skriv uttrycket."
    Finnish -> "Kirjoita ilmaus."
    Czech -> "Napište výraz."
    Mandarin -> "写出对应的表达。"
    French -> "Écrivez l’expression."
    English -> "Write the expression."
