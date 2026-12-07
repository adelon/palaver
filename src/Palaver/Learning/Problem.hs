module Palaver.Learning.Problem (Problem (..), integrity) where

import Data.Bifunctor (first)
import Data.Text (Text)

data Problem = BadInput | BodyTooLarge | MissingAnswer | AnswerTooLong | DescriptionAnswerTooLong | AnswerExceedsRoom | BadCsrf | MissingResource
    | ActivityConflict | EndedActivity | BrokenInvariant Text | UnavailableSpeech
    deriving stock (Eq, Show)

integrity :: Either Text a -> Either Problem a
integrity = first BrokenInvariant
