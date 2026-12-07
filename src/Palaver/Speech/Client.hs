module Palaver.Speech.Client (createSpeechService) where

import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Maybe (mapMaybe)
import Palaver.Language (languageTag, parseLanguage)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Palaver.Speech.Service
import Palaver.Web.ErrorLog (logErrorReference)
import Network.HTTP.Client
import Network.HTTP.Types (statusCode)
import Control.Monad (void)

createSpeechService :: Maybe SpeechConfig -> IO (Either Text SpeechService)
createSpeechService Nothing = pure (Right disabledSpeechService)
createSpeechService (Just config) = do
    parsed <- try (parseRequest (speechUrl config))
    case parsed of
        Left (_ :: HttpException) -> pure (Left "Invalid PALAVER_TTS_URL")
        Right base
            | secure base || host base `notElem` ["127.0.0.1", "localhost", "::1", "[::1]"]
                || path base /= "/" || queryString base /= "" || not (null (requestHeaders base)) ->
                pure (Left "PALAVER_TTS_URL must be an HTTP loopback origin without credentials, path, or query")
            | otherwise -> do
                manager <- newManager (managerSetProxy noProxy defaultManagerSettings)
                let request = base
                        { requestHeaders = [("Authorization", "Bearer " <> Text.encodeUtf8 (speechToken config))]
                        , redirectCount = 0
                        , checkResponse = \_ _ -> pure ()
                        }
                health <- try $ withResponse request{path = "/health", responseTimeout = responseTimeoutMicro 5000000} manager $ \response -> do
                    body <- readBounded 8192 (responseBody response)
                    pure $ do
                        bytes <- body
                        if statusCode (responseStatus response) /= 200 then Left "Speech health request failed" else pure ()
                        value <- either (const (Left "Invalid speech health JSON")) Right (Aeson.eitherDecode bytes)
                        either (Left . Text.pack) Right (parseEither parseHealth value)
                case health of
                    Left (_ :: HttpException) -> pure (Left "Cannot reach speech worker; start it before Palaver")
                    Right (Left message) -> pure (Left message)
                    Right (Right languages) -> pure $ Right $ SpeechService languages $ \target -> do
                        result <- try $ withResponse request
                            { path = "/synthesize", method = "POST"
                            , requestHeaders = ("Content-Type", "application/json") : requestHeaders request
                            , responseTimeout = responseTimeoutMicro 120000000
                            , requestBody = RequestBodyLBS $ Aeson.encode $ Aeson.object
                                [ "schema_version" Aeson..= (1 :: Int)
                                , "language" Aeson..= languageTag (speechLanguage target)
                                , "text" Aeson..= speechText target
                                ]
                            } manager $ \response -> do
                                let ok = statusCode (responseStatus response) == 200
                                body <- readBounded (if ok then 8 * 1024 * 1024 else 8192) (responseBody response)
                                pure $ do
                                    bytes <- body
                                    if not ok then Left ("Speech worker returned HTTP " <> Text.pack (show (statusCode (responseStatus response)))) else pure ()
                                    if fmap (BS.takeWhile (/= 59)) (lookup "Content-Type" (responseHeaders response)) /= Just "audio/wav"
                                        || LBS.take 4 bytes /= "RIFF" || LBS.take 4 (LBS.drop 8 bytes) /= "WAVE"
                                        then Left "Speech worker returned invalid WAV"
                                        else Right (SpeechAudio bytes)
                        case result of
                            Left (_ :: HttpException) -> do
                                void (logErrorReference "Speech request failed" [("reason", "worker connection or timeout")])
                                pure (Left SpeechUnavailable)
                            Right (Left message) -> do
                                void (logErrorReference "Speech request failed" [("reason", message)])
                                pure (Left SpeechBackendFailure)
                            Right (Right audio) -> pure (Right audio)
  where
    parseHealth = Aeson.withObject "SpeechHealth" $ \object -> do
        schema <- object Aeson..: "schema_version"
        ready <- object Aeson..: "ready"
        languages <- object Aeson..: "languages"
        if schema /= (1 :: Int) || not ready || null languages
            || any (Text.null . Text.strip) languages
            then fail "Unsupported or unready speech worker"
            else pure (Set.fromList (mapMaybe parseLanguage languages))

readBounded :: Int -> BodyReader -> IO (Either Text LBS.ByteString)
readBounded limit reader = go limit []
  where
    go remaining chunks = do
        chunk <- brRead reader
        if BS.null chunk then pure (Right (LBS.fromChunks (reverse chunks)))
        else if BS.length chunk > remaining then pure (Left "Speech response exceeds size limit")
        else go (remaining - BS.length chunk) (chunk : chunks)
