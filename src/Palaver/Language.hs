module Palaver.Language (Language (..), languageTag, parseLanguage, requireLanguage, selectorLanguages, languages) where

import Data.Aeson (FromJSON (..), ToJSON (..), withText, ToJSONKey (..))
import Data.Aeson.Types (toJSONKeyText)
import qualified Data.Text as T
import Data.Data (Data)
import Data.List (find)
import Data.Text (Text)

data Language = English | Swedish | German | Finnish | Czech | Mandarin | French
    deriving stock (Data, Eq, Show, Bounded, Enum)

-- Preserve tag ordering in maps and seeded choices independently of selector order.
instance Ord Language where
    compare a b = compare (languageTag a) (languageTag b)

selectorLanguages :: [Language]
selectorLanguages = [English, Swedish, German, Finnish, Czech, Mandarin, French]

languageTag :: Language -> Text
languageTag English = "en"
languageTag Swedish = "sv"
languageTag German = "de"
languageTag Finnish = "fi"
languageTag Czech = "cs"
languageTag Mandarin = "cmn-Hans"
languageTag French = "fr"

parseLanguage :: Text -> Maybe Language
parseLanguage tag = find ((== tag) . languageTag) [minBound .. maxBound]

requireLanguage :: Text -> Either Text Language
requireLanguage tag = maybe (Left ("Unknown language: " <> tag)) Right (parseLanguage tag)

instance ToJSON Language where
    toJSON = toJSON . languageTag
    toEncoding = toEncoding . languageTag

instance ToJSONKey Language where
    toJSONKey = toJSONKeyText languageTag

instance FromJSON Language where
    parseJSON = withText "Language" (either (fail . T.unpack) pure . requireLanguage)

endonym :: Language -> Text
endonym English = "English"
endonym Swedish = "Svenska"
endonym German = "Deutsch"
endonym Finnish = "Suomi"
endonym Czech = "Čeština"
endonym Mandarin = "简体中文"
endonym French = "Français"

languages :: [(Text,Text)]
languages = [(languageTag language,endonym language) | language <- selectorLanguages]
