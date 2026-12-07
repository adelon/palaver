module Palaver.Learning.Rating (parseRating, ratingText) where

import Data.Foldable (find)
import Data.Text (Text)
import FSRS.Types (Rating (..), allRatings)

parseRating :: Text -> Either Text Rating
parseRating tag = maybe (Left "Invalid rating") Right (find ((== tag) . ratingText) allRatings)

ratingText :: Rating -> Text
ratingText Again = "again"
ratingText Hard = "hard"
ratingText Good = "good"
ratingText Easy = "easy"
