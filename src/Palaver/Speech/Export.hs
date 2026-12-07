module Palaver.Speech.Export (speechInventory, configuredLanguages) where

import Control.Monad (unless, when)
import Data.Aeson (eitherDecodeStrict', withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text qualified as T
import Paths_palaver (getDataFileName)
import System.Environment (lookupEnv)
import System.IO.Error (tryIOError)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Palaver.Content.Compile (constructionSamples)
import Palaver.Content.Course
import Palaver.Content.Vocabulary
import Palaver.Exercise.Task
import Palaver.Speech.Plan (taskUtterances)
import Palaver.Speech.Service
import Palaver.Language (Language, parseLanguage)

-- Must list every utterance playback can request (see Speech.Plan), for every
-- cue: some spoken questions are in the cue language.
speechInventory :: [CompiledCourse] -> Either Text [(Language,Text)]
speechInventory courses = Set.toAscList . Set.fromList . concat <$> traverse courseSpeech courses
  where
    courseSpeech course = do
        samples <- authoredTasks course
        let target = courseTarget course
            authored = [task | (_,_,_,task) <- samples]
            reviews = [CommunicationData (CommunicationCard selected material)
                | (_,_,selected,presentations) <- constructionSamples course, material <- Map.elems presentations]
            vocabulary = [(target,text) | item <- Map.elems (courseVocabulary course)
                , text <- itemStudyForm item : Map.findWithDefault [] target (itemReferences item)]
            spoken = [(speechLanguage part,speechText part)
                | task <- authored <> reviews, part <- taskUtterances target task]
        pure (vocabulary <> spoken)

-- The exporter needs the worker's declared voice languages. Opening voice
-- recordings and validating synthesis parameters belong to the worker.
configuredLanguages :: [Language] -> IO (Either Text [Language])
configuredLanguages published = do
    override <- lookupEnv "TTS_CONFIG"
    path <- case override of
        Just file | not (null file) -> pure file
        _ -> getDataFileName "workers/tts/config.json"
    bytes <- tryIOError (BS.readFile path)
    pure $ case bytes of
        Left err -> Left (T.pack (show err))
        Right contents -> case eitherDecodeStrict' contents >>= parseEither voiceTable of
            Left err -> Left (T.pack path <> ": " <> T.pack err)
            Right voices -> case [language | tag <- Map.keys voices, Just language <- [parseLanguage tag], language `elem` published] of
                [] -> Left (T.pack path <> ": no configured voice has a published course")
                usable -> Right usable
  where
    voiceTable = withObject "worker config" $ \config -> do
        version <- config .: "schema_version"
        unless (version == (1 :: Int)) (fail "unsupported worker config schema_version")
        voices <- config .: "voices" :: Parser (Map.Map Text Text)
        when (Map.null voices) (fail "configure at least one voice")
        mapM_ validate (Map.toList voices)
        pure voices
    validate (tag,path) = do
        let alpha c = isAsciiLower c || isAsciiUpper c
            subtag part = not (T.null part) && T.all (\c -> alpha c || isDigit c) part
        case T.splitOn "-" tag of
            first:rest | not (T.null first) && T.all alpha first && all subtag rest -> pure ()
            _ -> fail ("invalid voice language: " <> show tag)
        when (T.null (T.strip path)) (fail ("empty voice path for " <> T.unpack tag))
