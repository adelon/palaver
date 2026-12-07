module Palaver.Exercise.Submission (Submission (..), submissionValue, parseSubmission) where

import Control.Monad (unless)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Text qualified as T
import FSRS.Types (Rating)
import Palaver.Exercise.Match
import Palaver.Exercise.Story
import Palaver.Exercise.Writing
import Palaver.Learning.Rating

data Submission = Answer Text | MatchChoice MatchSide Text | SelfRate Rating | WritingResult WritingReport
    | StorySubmission StoryAction
    | FinishUnassessed | FinishAssisted | FinishStudy | FinishDescription
    deriving stock (Eq, Show)
submissionValue :: Submission -> Value
submissionValue FinishUnassessed = object ["kind" .= ("unassessed" :: Text)]
submissionValue FinishAssisted = object ["kind" .= ("assisted" :: Text)]
submissionValue FinishStudy = object ["kind" .= ("study" :: Text)]
submissionValue (StorySubmission action) = object ["kind" .= ("story" :: Text),"story" .= storyActionValue action]
submissionValue (Answer text) = object ["kind" .= ("answer" :: Text),"answer" .= text]
submissionValue (MatchChoice side key) = object ["kind" .= ("match" :: Text),"side" .= matchSideText side,"item" .= key]
submissionValue (SelfRate rating) = object ["kind" .= ("rating" :: Text),"rating" .= ratingText rating]
submissionValue (WritingResult report) = writingValue report
submissionValue FinishDescription = object ["kind" .= ("finish-description" :: Text)]

parseSubmission :: Value -> Parser Submission
parseSubmission value = withObject "Submission" decode value
  where
    decode o = do
        kind <- o .: "kind"
        command <- case kind :: Text of
            "answer" -> Answer <$> o .: "answer"
            "match" -> MatchChoice <$> (o .: "side" >>= either (fail . T.unpack) pure . parseMatchSide) <*> o .: "item"
            "rating" -> SelfRate <$> (o .: "rating" >>= either (fail . T.unpack) pure . parseRating)
            "writing" -> WritingResult <$> parseWriting value
            "study" -> pure FinishStudy
            "assisted" -> pure FinishAssisted
            "unassessed" -> pure FinishUnassessed
            "finish-description" -> pure FinishDescription
            "story" -> StorySubmission <$> (o .: "story" >>= withObject "Story action" (\fields -> do
                action <- fields .: "action"
                index <- fields .: "beat"
                case action :: Text of
                    "choose" -> ChooseStory index <$> fields .: "answer"
                    "reveal" -> pure (RevealStory index)
                    "continue" -> pure (ContinueStory index)
                    _ -> fail "Unknown story action"))
            _ -> fail "Unknown exercise submission"
        unless (submissionValue command == value) (fail "Unexpected or missing submission fields")
        pure command
