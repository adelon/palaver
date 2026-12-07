module Palaver.Exercise.Answer (answerCharacterLimit, answerFits) where

import Data.Text (Text)
import Data.Text qualified as T

answerCharacterLimit :: Int
answerCharacterLimit = 512

answerFits :: Text -> Bool
answerFits text = T.length text <= answerCharacterLimit
