module Palaver.GF.Input (prepareInput, unlexGF) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Normalize (NormalizationMode (NFC), normalize)

prepareInput :: Text -> Text
prepareInput = normalize NFC

-- Apply GF's control tokens: "&+" joins the next token to the previous one
-- (e.g. a Finnish question suffix to its verb), "&|" capitalizes the next token.
unlexGF :: Text -> Text
unlexGF = T.concat . render True id . T.words
  where
    render _ _ [] = []
    render bind capitalize (token:rest) = case token of
        "&+" -> render True capitalize rest
        "&|" -> render bind (\word -> T.toUpper (T.take 1 word) <> T.drop 1 word) rest
        _ -> (if bind then "" else " ") : capitalize token : render False id rest
