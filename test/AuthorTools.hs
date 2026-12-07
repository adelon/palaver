module AuthorTools (tests) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson (Value, eitherDecode, withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Data.ByteString qualified as BS
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Directory (doesFileExist, findExecutable, getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import System.Process (callProcess, proc, readCreateProcessWithExitCode, CreateProcess (env))
import Palaver.Assets
import Palaver.Web.Static
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit

tests :: TestTree
tests = withResource programs (const (pure ())) $ \tools -> testGroup "author tools"
    [ testCase "public assets and ordered activity digest inputs" $ do
        map assetName behaviorAssets @?= ["htmx.min.js","palaver.js","hanzi-writer.js","palaver-script.js","hanzi-phrasebook.json"]
        map assetName publicAssets @?= nub (map assetName publicAssets)
        forM_ publicAssets $ \asset -> do
            found <- lookupStaticAsset (assetName asset)
            case found of
                Nothing -> assertFailure (show (assetName asset))
                Just file -> doesFileExist (staticAssetPath file) >>= assertBool (packagedFile asset)
        lookupStaticAsset "../workers/tts/config.json" >>= (@?= Nothing)
    , testCase "course report" $ (fst <$> tools) >>= \program -> export program [] "--json" $ \bytes -> do
        value <- decode bytes
        (revision,artifacts,catalogue) <- parse (withObject "report" $ \o -> (,,) <$> o .: "revision" <*> o .: "artifacts" <*> o .: "courses") value
        assertBool "content revision" (not (T.null revision))
        details <- traverse (parse (withObject "artifact" $ \a -> (,,) <$> a .: "id" <*> a .: "path" <*> a .: "fingerprint")) artifacts
        sort [name :: Text | (name,_,_) <- details] @?= ["address","everyday","learning","response","stories"]
        forM_ details $ \(_,path,fingerprint) -> do
            exists <- doesFileExist path
            assertBool path exists
            assertBool "artifact fingerprint" (not (T.null fingerprint))
        entries <- traverse (parse (withObject "course" $ \c -> (,) <$> c .: "course" <*> c .: "tasks")) catalogue
        case lookup ("a1-sv" :: Text) entries of
            Nothing -> assertFailure "Swedish course missing from report"
            Just tasks -> do
                keys <- traverse (parse (withObject "task" $ \o -> (,,) <$> o .: "lesson" <*> o .: "step" <*> o .: "cue")) tasks
                assertBool "Swedish description in English" (("simple-descriptions","red-house","en") `elem` (keys :: [(Text,Text,Text)]))
    , testCase "author preview includes vocabulary and construction reviews" $ (fst <$> tools) >>= \program ->
        forM_ [("a1-sv", ["meaning:lexical:fox_N", "gender:lexical:fox_N"]), ("mandarin-writing", ["writing:cmn-hans.4f60"])] $
            \(course,keys) -> withFilePath $ \path -> do
                callProcess program ["--preview",course,"en",path]
                (_,reviews) <- BS.breakSubstring "<h2>Review cards</h2>" <$> BS.readFile path
                let heading key = "<h3>" <> key <> "</h3>"
                forM_ keys $ \key -> assertBool (show key) (heading key `BS.isInfixOf` reviews)
                let clock = heading "construction:tell-clock"
                    (_,firstClock) = BS.breakSubstring clock reviews
                assertBool "both clock cases are previewed" (clock `BS.isInfixOf` BS.drop (BS.length clock) firstClock)
    , testCase "speech manifest" $ (snd <$> tools) >>= \program -> export program ["--languages","de"] "--output" $ \bytes -> do
        values <- traverse decode (BLC.lines bytes)
        rows <- traverse (parse (withObject "utterance" $ \o -> (,,,) <$> o .: "language" <*> o .: "text" <*> o .: "id" <*> o .: "revision")) values
        let utterances = [(lang,txt,key) | (lang,txt,key,_) <- rows] :: [(Text,Text,Text)]
            revisions = nub [revision | (_,_,_,revision) <- rows] :: [Text]
        utterances @?= sort utterances
        assertBool "stable German utterance identity" (("de","der Fuchs","de:b11708efc52485d7") `elem` utterances)
        assertBool "one nonempty manifest revision" (case revisions of [r] -> not (T.null r); _ -> False)
    , testCase "relative launcher and exporter config from another directory" $ do
        program <- snd <$> tools
        callProcess "bash" ["test/tts-config.sh",program]
    , testCase "worker voice configuration and explicit selection" $ do
        program <- snd <$> tools
        environment <- filter ((/= "TTS_CONFIG") . fst) <$> getEnvironment
        let run args override = readCreateProcessWithExitCode
                (proc program args){env=Just (override <> environment)} ""
            inspect path = do
                rows <- BL.readFile path >>= traverse decode . BLC.lines
                sort . nub <$> traverse (parse (withObject "utterance" (.: "language"))) rows
        withFilePath $ \out -> withFilePath $ \config -> do
            let exportWith args cfg = run (["--output",out] <> args) cfg
                configured = [("TTS_CONFIG",config)]
            (defaultExit,_,_) <- exportWith [] []
            defaultExit @?= ExitSuccess
            inspect out >>= (@?= (["de","fi","fr","sv"] :: [Text]))
            BS.writeFile config "{\"schema_version\":1,\"voices\":{\"fi\":\"reference.wav\",\"it\":\"other.wav\"}}"
            (customExit,_,_) <- exportWith [] configured
            customExit @?= ExitSuccess
            inspect out >>= (@?= (["fi"] :: [Text]))
            (explicitExit,_,_) <- exportWith ["--languages","en"] [("TTS_CONFIG",config <> ".missing")]
            explicitExit @?= ExitSuccess
            inspect out >>= (@?= (["en"] :: [Text]))
            forM_ ["{\"schema_version\":2,\"voices\":{\"de\":\"x\"}}",
                   "{\"schema_version\":1,\"voices\":{\"fi\":\"\"}}",
                   "{\"schema_version\":1,\"voices\":{\"it\":\"x\"}}"] $ \bad -> do
                BS.writeFile config bad
                (status,_,message) <- exportWith [] configured
                assertBool message (status /= ExitSuccess && not (null message))
    ]
  where
    programs = (,) <$> required "palaver-content-check" <*> required "palaver-speech-export"
    required tool = findExecutable tool >>= maybe (assertFailure (tool <> " missing. Run cabal test palaver-test to supply the package build tools.")) pure
    decode :: BL.ByteString -> IO Value
    decode = either fail pure . eitherDecode
    parse parser = either fail pure . parseEither parser

export :: FilePath -> [String] -> String -> (BL.ByteString -> IO a) -> IO a
export program arguments option check = withFilePath $ \path -> do
    callProcess program (arguments <> [option,path])
    BL.readFile path >>= check

withFilePath :: (FilePath -> IO a) -> IO a
withFilePath action = do
    tmp <- getTemporaryDirectory
    bracket (do (path,h) <- openTempFile tmp "palaver-export"; hClose h; pure path) removeFile action
