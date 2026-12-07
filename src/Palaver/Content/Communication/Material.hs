module Palaver.Content.Communication.Material (
    Utterance (..), MaterialPart (..), Assessment (..), Classification (..), Normalization (..),
    Material (..), AnswerPolicy, answerPolicy, materialAnswers, normalizeAnswer, classifyAnswer, answerOutcome,
    ClassifiedOutcome (..), Feedback (..), feedbackText, feedbackByCode, partText, assessmentText,
    classificationText, parseClassification, materialValue, validateContrasts, phraseNormalization, numericNormalization,
) where

import Palaver.Types.Code (decodeCode)
import Palaver.Copy (UiMessage (UiCorrectSentence), uiText)
import Data.Maybe (fromMaybe)
import Palaver.Language (Language (Mandarin))
import Control.Monad (foldM, forM_, unless, when)
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Char (isDigit, isSpace)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Input (prepareInput)

data Utterance = Utterance {utteranceLanguage :: Language, utteranceText :: Text, utterancePronunciation :: Maybe Text}
    deriving stock (Eq, Ord, Show)
data MaterialPart = Uttered Utterance | Prose Text
    deriving stock (Eq, Ord, Show)
data Assessment = Study | MentalRecall | TypedRecall | Recognition
    deriving stock (Eq, Ord, Show)
data Classification = Achieved | AppropriateAlternative | Conflicting
    deriving stock (Eq, Ord, Show, Enum, Bounded)
data Feedback = Acknowledgement Language | AuthoredFeedback Text
    deriving stock (Eq, Show)

feedbackText :: Feedback -> Text
feedbackText (Acknowledgement language) = uiText language UiCorrectSentence
feedbackText (AuthoredFeedback text) = text

feedbackByCode :: Material -> Map Text Text
feedbackByCode = Map.mapKeys classificationText . Map.map feedbackText . policyFeedback . materialPolicy

data Normalization = FoldedWords | HanResponse | PhraseWords | HanPhrase | NumericWords | NumericHan
    deriving stock (Eq, Show)

phraseNormalization, numericNormalization :: Language -> Normalization
phraseNormalization Mandarin = HanPhrase
phraseNormalization _ = PhraseWords
numericNormalization Mandarin = NumericHan
numericNormalization _ = NumericWords

data ClassifiedOutcome = ClassifiedOutcome { outcomeClass :: Classification, outcomeFeedback :: Feedback }
    deriving stock (Eq, Show)

data AnswerPolicy = AnswerPolicy
    { policyNormalization :: Normalization
    , policyAnswers :: Map Text Classification
    , policyFeedback :: Map Classification Feedback
    } deriving stock (Eq, Show)

data Material = Material
    { materialInstruction :: Text, materialPrompt :: MaterialPart
    , materialContext :: [MaterialPart], materialHelp :: Maybe Text
    , materialModel :: MaterialPart, materialModelHelp :: Maybe Text
    , materialAssessment :: Assessment, materialPolicy :: AnswerPolicy
    , materialChoices :: [(Text,Text)]
    } deriving stock (Eq, Show)

normalizeAnswer :: Normalization -> Text -> Text
normalizeAnswer policy raw = case policy of
    FoldedWords -> wordsFolded answer
    HanResponse -> han answer
    PhraseWords -> wordsFolded (phraseTypography answer)
    HanPhrase -> han (phraseTypography answer)
    NumericWords -> wordsFolded (numericTypography answer)
    NumericHan -> hanNumericSpacing (numericTypography answer)
  where
    answer = T.dropWhileEnd sentenceEnding (prepareInput raw)
    sentenceEnding c = isSpace c || c `elem` (".!?．。！？" :: String)
    wordsFolded = T.toCaseFold . T.unwords . T.words
    han = T.concat . T.words

-- Punctuation beside a number stays: "12:30" or "1,5" mean something else
-- without it.
numericTypography :: Text -> Text
numericTypography = T.pack . go Nothing . T.unpack
  where
    go _ [] = []
    go previous (c:rest) = rendered : go (if isSpace c then previous else Just c) rest
      where
        besideNumber = maybe False numericChar previous
            || case dropWhile isSpace rest of next:_ -> numericChar next; [] -> False
        rendered
            | c `elem` (",.:;，．：；" :: String) && besideNumber = c
            | c `elem` (",.!?;:，．。！？；：" :: String) = ' '
            | c `elem` ['’','‘'] = '\''
            | otherwise = c

numericChar :: Char -> Bool
numericChar c = isDigit c || c `elem` ("零〇一二两三四五六七八九十百千万亿" :: String)

-- Drop spaces in Han text, except between two numerals: "1 2" must not
-- become "12", nor "一 二" "一二".
hanNumericSpacing :: Text -> Text
hanNumericSpacing = T.pack . go Nothing . T.unpack . T.unwords . T.words
  where
    go _ [] = []
    go previous (' ':next:rest)
        | maybe False numericChar previous && numericChar next = ' ' : go Nothing (next:rest)
        | otherwise = go previous (next:rest)
    go _ (c:rest) = c : go (Just c) rest

-- Remove sentence punctuation only. Apostrophes, hyphens, accents and tone
-- marks are part of words (French "l'eau") and must stay.
phraseTypography :: Text -> Text
phraseTypography = T.map apostrophe . T.map sentenceMark
  where
    apostrophe c | c `elem` ['’','‘'] = '\''
                 | otherwise = c
    sentenceMark c | c `elem` (",.!?;:，。！？；：" :: String) = ' '
                   | otherwise = c

answerPolicy :: Normalization -> [(Text,Classification)] -> Map Classification Feedback -> Either Text AnswerPolicy
answerPolicy normalization forms feedback = do
    answers <- foldM add Map.empty forms
    forM_ (nub (Map.elems answers)) $ \classification ->
        case Map.lookup classification feedback of
            Just value | not (T.null (T.strip (feedbackText value))) -> Right ()
            _ -> Left ("Missing localized outcome feedback for " <> classificationText classification)
    pure (AnswerPolicy normalization answers feedback)
  where
    add table (raw,classification) = do
        let key = normalizeAnswer normalization raw
        when (T.null key) (Left "Empty classified answer")
        case Map.lookup key table of
            Just previous | previous /= classification -> Left ("Conflicting normalized answer classes: " <> key)
            _ -> Right (Map.insert key classification table)

materialAnswers :: Material -> Map Text Classification
materialAnswers = policyAnswers . materialPolicy

classifyAnswer :: Material -> Text -> Maybe Classification
classifyAnswer material answer = Map.lookup (normalizeAnswer (policyNormalization policy) answer) (policyAnswers policy)
  where policy = materialPolicy material

answerOutcome :: Material -> Text -> Maybe ClassifiedOutcome
answerOutcome material answer = do
    classification <- classifyAnswer material answer
    ClassifiedOutcome classification <$> Map.lookup classification (policyFeedback (materialPolicy material))

partText :: MaterialPart -> Text
partText (Uttered utterance) = utteranceText utterance
partText (Prose prose) = prose

utteranceValue :: Utterance -> Value
utteranceValue u = object ["language" .= utteranceLanguage u,"text" .= utteranceText u,"pronunciation" .= utterancePronunciation u]
partValue :: MaterialPart -> Value
partValue (Uttered u) = object ["utterance" .= utteranceValue u]
partValue (Prose text) = object ["prose" .= text]
assessmentText :: Assessment -> Text
assessmentText Study = "study"
assessmentText MentalRecall = "mental-recall"
assessmentText TypedRecall = "typed-recall"
assessmentText Recognition = "recognition"
classificationText :: Classification -> Text
classificationText Achieved = "achieved"
classificationText AppropriateAlternative = "appropriate-alternative"
classificationText Conflicting = "conflicting"
parseClassification :: Text -> Parser Classification
parseClassification = decodeCode "response classification" classificationText

materialValue :: Material -> Value
materialValue m = object
    ["instruction" .= materialInstruction m,"prompt" .= partValue (materialPrompt m)
    ,"context" .= map partValue (materialContext m),"help" .= materialHelp m
    ,"model" .= partValue (materialModel m),"modelHelp" .= fromMaybe "" (materialModelHelp m)
    ,"assessment" .= assessmentText (materialAssessment m)
    ,"normalization" .= (case policyNormalization (materialPolicy m) of FoldedWords -> "folded-words"; HanResponse -> "han-response"; PhraseWords -> "phrase-words"; HanPhrase -> "han-phrase"; NumericWords -> "numeric-words"; NumericHan -> "numeric-han" :: Text)
    ,"answers" .= Map.map classificationText (materialAnswers m),"feedback" .= feedbackByCode m,"choices" .= materialChoices m]

-- Cases the learner can't tell apart before answering must accept the same
-- answers.
validateContrasts :: [Material] -> Either Text ()
validateContrasts materials = mapM_ check (Map.elems groups)
  where
    prompt m = (materialInstruction m, materialPrompt m, materialContext m, materialAssessment m, materialChoices m)
    accepted m = (policyNormalization (materialPolicy m), materialAnswers m)
    groups = Map.fromListWith (<>) [(prompt m, [accepted m]) | m <- materials]
    check [] = Right ()
    check (first:rest) = unless (all (== first) rest) (Left "Cases with the same prompt must accept the same answers")
