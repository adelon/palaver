module Palaver.Content.Surface
    ( capitalize, questionText, sentenceText, promptSeparator, sentenceSeparator ) where

import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Presentation (Presentation (Natural))
import Palaver.Language (Language (French, Mandarin))

capitalize :: Text -> Text
capitalize text = T.toUpper (T.take 1 text) <> T.drop 1 text

questionText :: Presentation -> Text -> Text
questionText (Natural Mandarin) text = text <> "？"
questionText (Natural French) text = capitalize text <> "\x202f?"
questionText _ text = capitalize text <> "?"

sentenceText :: Language -> Text -> Text
sentenceText language text = capitalize text <> if language == Mandarin then "。" else "."

-- Separates a label or setting from what follows it: a learner-facing label
-- and its value, or an authored setting and its instruction.
promptSeparator, sentenceSeparator :: Language -> Text
promptSeparator Mandarin = "："
promptSeparator French = "\x202f: "
promptSeparator _ = ": "
sentenceSeparator Mandarin = "。"
sentenceSeparator _ = ". "
