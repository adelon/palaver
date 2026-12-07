module Palaver.Interaction.Predication (
    sentenceLink, normalizeSlot, normalizeWhole,
    textWithinBounds, expectedSlot, otherWitnesses,
) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Palaver.GF.Input (prepareInput)
import Palaver.Interaction.Types

normalizeSlot :: Text -> Text
normalizeSlot = T.toLower . T.unwords . T.words . prepareInput

normalizeWhole :: Text -> Text
normalizeWhole raw = let text = normalizeSlot raw in maybe text T.stripEnd (T.stripSuffix "." text)

textWithinBounds :: Text -> Bool
textWithinBounds raw = bounded raw && bounded (normalizeSlot raw)
  where bounded = (<= 256) . BS.length . T.encodeUtf8

expectedSlot :: PreparedPredication -> SlotId -> Text
expectedSlot p SubjectSlot = predicationSubject p
expectedSlot p AdjectiveSlot = predicationAdjective p

otherWitnesses :: PreparedPredication -> [Witness]
otherWitnesses p = filter ((/= normalizeSlot (predicationAdjective p)) . normalizeSlot . witnessAdjective) (predicationWitnesses p)

-- length is safe: preparation checks that the sentence starts with the
-- subject and ends with the adjective.
sentenceLink :: PreparedPredication -> Text
sentenceLink p = T.dropEnd (T.length (predicationAdjective p)) (T.drop (T.length (predicationSubject p)) (predicationSentence p))
