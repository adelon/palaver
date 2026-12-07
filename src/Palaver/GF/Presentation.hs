module Palaver.GF.Presentation
    ( Presentation (..), presentationTag, concreteSuffix
    , PresentationRole (..), SurfaceCodec (..), presentationRole, presentationCodec
    ) where

import Data.Text (Text)
import Palaver.Language

data Presentation = Natural Language | MandarinPinyin | SwedishEnglishGloss | EnglishInterlinear | FinnishInterlinear
    deriving stock (Eq, Show)

instance Ord Presentation where
    compare a b = compare (presentationTag a) (presentationTag b)

presentationTag :: Presentation -> Text
presentationTag (Natural language) = languageTag language
presentationTag MandarinPinyin = "cmn-Latn-pinyin"
presentationTag SwedishEnglishGloss = "sv-x-gloss-en"
presentationTag EnglishInterlinear = "en-x-il"
presentationTag FinnishInterlinear = "fi-x-il"

concreteSuffix :: Presentation -> Text
concreteSuffix (Natural language) = case language of
    English -> "Eng"
    German -> "Ger"
    Swedish -> "Swe"
    Finnish -> "Fin"
    Czech -> "Cze"
    Mandarin -> "CmnHans"
    French -> "Fre"
concreteSuffix MandarinPinyin = "CmnPinyin"
concreteSuffix SwedishEnglishGloss = "SweGlossEng"
concreteSuffix EnglishInterlinear = "EngInterlinear"
concreteSuffix FinnishInterlinear = "FinInterlinear"

data PresentationRole = NaturalText | Pronunciation | Interlinear | Gloss deriving stock (Eq, Ord, Show)
data SurfaceCodec = SpacedText | HanCharacters deriving stock (Eq, Ord, Show)

presentationRole :: Presentation -> PresentationRole
presentationRole (Natural _) = NaturalText
presentationRole MandarinPinyin = Pronunciation
presentationRole SwedishEnglishGloss = Gloss
presentationRole EnglishInterlinear = Interlinear
presentationRole FinnishInterlinear = Interlinear

presentationCodec :: Presentation -> SurfaceCodec
presentationCodec (Natural Mandarin) = HanCharacters
presentationCodec _ = SpacedText
