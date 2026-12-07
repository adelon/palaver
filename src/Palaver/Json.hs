module Palaver.Json (encodeJson, jsonBytes, decodeJson, parseJson) where

import Data.Aeson (Value, encode, eitherDecodeStrict')
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T

jsonBytes :: Value -> ByteString
jsonBytes = BL.toStrict . encode

encodeJson :: Value -> Text
encodeJson = T.decodeUtf8 . jsonBytes
decodeJson :: Text -> Either Text Value
decodeJson = first T.pack . eitherDecodeStrict' . T.encodeUtf8
parseJson :: (Value -> Parser a) -> Text -> Either Text a
parseJson parser source = decodeJson source >>= first T.pack . parseEither parser
