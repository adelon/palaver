module Palaver.Version.Hash (
    hashBytesHex,
    hashTextHex,
) where

import Data.Bits (xor)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word64, Word8)
import Numeric (showHex)

hashTextHex :: Text -> Text
hashTextHex =
    hashBytesHex . Text.encodeUtf8

-- | 64-bit FNV-1a, for version labels and cache busting. Not cryptographic:
-- don't use it for integrity checks or authentication.
hashBytesHex :: ByteString.ByteString -> Text
hashBytesHex bytes =
    Text.pack (leftPad 16 '0' (showHex hash ""))
  where
    hash = ByteString.foldl' fnv1a fnvOffset bytes

fnv1a :: Word64 -> Word8 -> Word64
fnv1a hash byte =
    (hash `xor` fromIntegral byte) * fnvPrime

fnvOffset :: Word64
fnvOffset =
    14695981039346656037

fnvPrime :: Word64
fnvPrime =
    1099511628211

leftPad :: Int -> Char -> String -> String
leftPad width char text =
    replicate (max 0 (width - length text)) char <> text
