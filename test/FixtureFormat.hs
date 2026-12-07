module FixtureFormat (htmlFixture, jsonFixture) where

import Data.Aeson (Value (..), eitherDecode, encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.Foldable (toList)
import Test.Tasty.HUnit ((@?=))

htmlFixture :: BL.ByteString -> BL.ByteString
htmlFixture = BL.intercalate "\n<" . BL.split '<'

jsonFixture :: BL.ByteString -> IO BL.ByteString
jsonFixture raw = do
    value <- either fail pure (eitherDecode raw)
    let formatted = pretty 0 value <> "\n"
    eitherDecode formatted @?= Right value
    pure formatted
  where
    pretty depth value = case value of
        Object entries -> block "{" "}" [encode (Key.toText key) <> ": " <> pretty (depth+1) item | (key,item) <- KeyMap.toAscList entries]
        Array entries -> block "[" "]" (map (pretty (depth+1)) (toList entries))
        scalar -> encode scalar
      where
        indent level = BL.replicate (2 * level) ' '
        block opener closer [] = opener <> closer
        block opener closer rows = opener <> "\n" <> BL.intercalate ",\n" (map (indent (depth+1) <>) rows) <> "\n" <> indent depth <> closer
