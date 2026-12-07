module Palaver.Exercise.Writing
    ( WritingOutcome (..), outcomeTag, parseOutcome, MistakeCount, mistakeCount, mistakeTotal
    , WritingCompletion (..), completionTag, writingRating, WritingReport (..), writingValue, parseWriting
    ) where

import Control.Monad (unless)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import Palaver.Types.Code (parseCode)
import Data.Text (Text)
import Data.Text qualified as T
import FSRS.Types (Rating)
import Palaver.Learning.Rating (ratingText, parseRating)

data WritingOutcome = QuizCompleted | AnswerRevealed deriving stock (Eq, Show, Enum, Bounded)

outcomeTag :: WritingOutcome -> Text
outcomeTag QuizCompleted = "quiz-completed"
outcomeTag AnswerRevealed = "answer-revealed"

parseOutcome :: Text -> Maybe WritingOutcome
parseOutcome = parseCode outcomeTag

newtype MistakeCount = MistakeCount {mistakeTotal :: Int} deriving stock (Eq, Show)

mistakeCount :: Int -> Maybe MistakeCount
mistakeCount n
    | n >= 0 && toInteger n <= 2147483647 = Just (MistakeCount n)
    | otherwise = Nothing

data WritingCompletion = GuidedWriting | RatedWriting Rating deriving stock (Eq, Show)

completionTag :: Bool -> Text
completionTag reviewed = if reviewed then "learner-rating" else "authored-continue"

writingRating :: WritingCompletion -> Maybe Rating
writingRating GuidedWriting = Nothing
writingRating (RatedWriting rating) = Just rating

data WritingReport = WritingReport
    { writingOutcome :: WritingOutcome, writingMistakes :: MistakeCount, writingCompletion :: WritingCompletion }
    deriving stock (Eq, Show)

writingValue :: WritingReport -> Value
writingValue report = object
    [ "kind" .= ("writing" :: Text), "outcome" .= outcomeTag (writingOutcome report)
    , "mistakes" .= mistakeTotal (writingMistakes report), "rating" .= fmap ratingText (writingRating (writingCompletion report)) ]

parseWriting :: Value -> Parser WritingReport
parseWriting value = flip (withObject "WritingReport") value $ \o -> do
    kind <- o .: "kind"
    unless (kind == ("writing" :: Text)) (fail "Expected a writing result")
    outcome <- o .: "outcome" >>= maybe (fail "Invalid writing outcome") pure . parseOutcome
    count <- o .: "mistakes" >>= maybe (fail "Invalid writing count") pure . mistakeCount
    rating <- o .: "rating" >>= traverse (either (fail . T.unpack) pure . parseRating)
    let report = WritingReport outcome count (maybe GuidedWriting RatedWriting rating)
    unless (writingValue report == value) (fail "Unexpected writing fields")
    pure report
