module Palaver.Types.Slug (
    isSafeSlug,
) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text

isSafeSlug :: Text -> Bool
isSafeSlug text =
    not (Text.null text) && Text.all isSafeSlugChar text

isSafeSlugChar :: Char -> Bool
isSafeSlugChar char =
    isAsciiLower char || isAsciiUpper char || isDigit char || char `elem` ("._-" :: String)
