module Palaver.Copy
    ( Message (..), UiMessage (..), DescriptionMessage (..), StrokeCount (..)
    , EverydayMessage (..), uiText, descriptionText, everydayText, languageName ) where

import Data.Text (Text)
import Palaver.Copy.Message
import Palaver.Language (Language (..))
import Palaver.Copy.English qualified as English
import Palaver.Copy.German qualified as German
import Palaver.Copy.Swedish qualified as Swedish
import Palaver.Copy.Finnish qualified as Finnish
import Palaver.Copy.Czech qualified as Czech
import Palaver.Copy.Mandarin qualified as Mandarin
import Palaver.Copy.French qualified as French

translate :: Language -> Message -> Text
translate language = case language of
    English -> English.translate
    German -> German.translate
    Swedish -> Swedish.translate
    Finnish -> Finnish.translate
    Czech -> Czech.translate
    Mandarin -> Mandarin.translate
    French -> French.translate

uiText :: Language -> UiMessage -> Text
uiText language = translate language . UI

descriptionText :: Language -> DescriptionMessage -> Text
descriptionText language = translate language . Description

everydayText :: Language -> EverydayMessage -> Text
everydayText language = translate language . Everyday

languageName :: Language -> Language -> Text
languageName language = translate language . LanguageName
