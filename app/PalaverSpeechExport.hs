module Main where

import Palaver.Language (languageTag, requireLanguage)
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Palaver.Content.Course
import Palaver.Content.Load
import Palaver.Speech.Export (configuredLanguages, speechInventory)
import Palaver.Version.Hash (hashBytesHex, hashTextHex)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory)

main :: IO ()
main = do
    args <- getArgs
    (content,rest) <- loadContentOptions args >>= either (die . T.unpack) pure
    (output,requested) <- either die pure (options ("build/speech/manifest.jsonl",Nothing) rest)
    let published = map courseTarget (Map.elems (loadedCourses content))
    languages <- maybe (configuredLanguages published >>= either (die . T.unpack) pure) pure requested
    if all (`elem` published) languages then pure () else die "An export language has no published course"
    records <- either (die . T.unpack) pure (speechInventory (Map.elems (loadedCourses content)))
    let selected = [(language,text) | (language,text) <- records, language `elem` languages]
        revision = hashBytesHex (BL.toStrict (encode selected))
    createDirectoryIfMissing True (takeDirectory output)
    BL.writeFile output (mconcat [encode (object ["id" .= (languageTag language <> ":" <> hashTextHex text),"language" .= language,"text" .= text,"revision" .= revision]) <> "\n"
        | (language,text) <- selected])
  where
    options current [] = Right current
    options (_,languages) ("--output":path:rest) = options (path,languages) rest
    options (path,_) ("--languages":languages:rest) = do
        selected <- either (Left . T.unpack) Right (traverse requireLanguage (T.splitOn "," (T.pack languages)))
        options (path,Just selected) rest
    options _ _ = Left "Usage: palaver-speech-export [--pgf GRAMMAR FILE]... [--output FILE.jsonl] [--languages sv,de]"
