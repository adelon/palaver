module Palaver.Script.Character (ScriptCharacterRef (..), WritingItem (..), characterRef, parseCharacterRef) where

import Data.Char (chr, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Vocabulary (VocabId)
import Numeric (readHex, showHex)

newtype ScriptCharacterRef = ScriptCharacterRef {unScriptCharacterRef :: Text}
    deriving stock (Eq, Ord, Show)
characterRef :: Char -> ScriptCharacterRef
characterRef c = ScriptCharacterRef ("cmn-hans." <> T.pack (showHex (ord c) ""))
parseCharacterRef :: Text -> Maybe ScriptCharacterRef
parseCharacterRef ref = do
    suffix <- T.stripPrefix "cmn-hans." ref
    case if T.length suffix <= 6 then readHex (T.unpack suffix) else [] of
        [(n,"")] | n <= 0x10ffff, n < 0xd800 || n > 0xdfff
            , let key = characterRef (chr n), unScriptCharacterRef key == ref -> Just key
        _ -> Nothing

data WritingItem = WritingItem
    { writingRef :: !ScriptCharacterRef, writingCharacter :: !Text
    , writingPhrase :: !VocabId, writingPosition :: !Int, writingLength :: !Int
    } deriving stock (Eq, Show)
