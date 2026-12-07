module Palaver.Config (AppConfig (..), loadConfig) where

import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Resources (GrammarPaths, grammarPathsFromEnvironment)
import Palaver.Speech.Service (SpeechConfig (..))
import System.Environment (getEnvironment)
import Text.Read (readMaybe)

data AppConfig = AppConfig
    { configHost :: String
    , configPort :: Int
    , configDatabasePath :: FilePath
    , configGrammarPaths :: GrammarPaths
    , configSpeech :: Maybe SpeechConfig
    }
    deriving stock (Eq, Show)

loadConfig :: IO (Either Text AppConfig)
loadConfig = configFromEnvironment <$> getEnvironment

configFromEnvironment :: [(String, String)] -> Either Text AppConfig
configFromEnvironment environment = do
    host <- maybe (Right "127.0.0.1") (nonEmpty "PALAVER_HOST") (value "PALAVER_HOST")
    port <- maybe (Right 3000) parsePort (value "PORT")
    database <- maybe (Right "palaver.sqlite3") (nonEmpty "DB_PATH") (value "DB_PATH")
    speech <- traverse speechConfig (value "PALAVER_TTS_URL")
    pure AppConfig
        { configHost = host
        , configPort = port
        , configDatabasePath = database
        , configGrammarPaths = grammarPathsFromEnvironment environment
        , configSpeech = speech
        }
  where
    value name = lookup name environment
    speechConfig rawUrl = do
        url <- nonEmpty "PALAVER_TTS_URL" rawUrl
        case value "PALAVER_TTS_TOKEN" of
            Just token | not (null token) && all (\c -> c >= '!' && c <= '~') token ->
                Right (SpeechConfig url (T.pack token))
            _ -> Left "PALAVER_TTS_TOKEN must be a nonempty printable ASCII token without spaces"

parsePort :: String -> Either Text Int
parsePort raw = case readMaybe raw :: Maybe Integer of
    Just port | port >= 1 && port <= 65535 -> Right (fromInteger port)
    _ -> Left "PORT must be an integer between 1 and 65535"

nonEmpty :: Text -> String -> Either Text String
nonEmpty name raw
    | T.null stripped = Left (name <> " is empty")
    | otherwise = Right (T.unpack stripped)
  where
    stripped = T.strip (T.pack raw)
