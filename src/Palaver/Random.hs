module Palaver.Random (freshId) where

import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)
import Numeric (showHex)
import System.Entropy (getEntropy)

freshId :: IO Text
freshId = bytesToHex <$> getEntropy 16

bytesToHex :: ByteString.ByteString -> Text
bytesToHex =
    Text.concat . map byteHex . ByteString.unpack

byteHex :: Word8 -> Text
byteHex byte =
    let hex = Text.pack (showHex byte "")
     in if Text.length hex == 1 then "0" <> hex else hex
