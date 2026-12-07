module Palaver.Speech.Service (
    SpeechConfig (..), SpeechText (..), SpeechAudio (..), SpeechError (..),
    SpeechService (..), disabledSpeechService,
) where

import Data.ByteString.Lazy (ByteString)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Palaver.Language (Language)

data SpeechConfig = SpeechConfig
    { speechUrl :: String
    , speechToken :: Text
    }
    deriving stock (Eq)

instance Show SpeechConfig where
    show _ = "SpeechConfig <redacted>"

data SpeechText = SpeechText
    { speechLanguage :: !Language
    , speechText :: !Text
    }
    deriving stock (Eq, Show)

newtype SpeechAudio = SpeechAudio {speechWav :: ByteString}

data SpeechError = SpeechDisabled | SpeechUnavailable | SpeechBackendFailure
    deriving stock (Eq, Show)

data SpeechService = SpeechService
    { speechLanguages :: Set Language
    , synthesizeSpeech :: SpeechText -> IO (Either SpeechError SpeechAudio)
    }

disabledSpeechService :: SpeechService
disabledSpeechService = SpeechService Set.empty (const (pure (Left SpeechDisabled)))
