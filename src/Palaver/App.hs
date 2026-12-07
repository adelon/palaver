module Palaver.App (runApp) where

import Control.Exception (bracket, displayException)
import Data.String (fromString)
import Data.Text qualified as T
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setBeforeMainLoop, setHost, setPort)
import Palaver.Config
import Palaver.Version.Activity (activityRevision)
import Palaver.Content.Load
import Palaver.Db.Connection
import Palaver.Exception (trySynchronous)
import Palaver.Learning.Service (Learning (..))
import Palaver.Learning.Store qualified as Store
import Palaver.Speech.Client (createSpeechService)
import Palaver.Web.Learning.App (mkApp)
import System.Exit (die)

runApp :: IO ()
runApp = do
    config <- loadConfig >>= either (die . T.unpack) pure
    content <- loadContent (configGrammarPaths config) >>= either (die . T.unpack) pure
    revision <- activityRevision (loadedRegistry content)
    let path = DatabasePath (configDatabasePath config)
    bracket (openAppDb path) closeAppDb $ \database -> do
        initialized <- trySynchronous (withAppDb database (\conn -> Store.initialize conn revision))
        case initialized of
            Left exception -> die (displayException exception)
            Right result -> either (die . T.unpack) pure result
        speech <- createSpeechService (configSpeech config) >>= either (die . T.unpack) pure
        let host = configHost config
            port = configPort config
            listening = putStrLn ("Listening on " <> host <> ", port " <> show port)
            settings = setBeforeMainLoop listening $ setHost (fromString host) $ setPort port defaultSettings
        runSettings settings (mkApp speech (Learning revision database content))
