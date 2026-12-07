module Palaver.Content.Localized
    ( Localized, localized, translations, BlankPolicy (..), compileTranslation, HelpEntry (..) ) where

import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Id (StepId)
import Palaver.Language

-- Retain authored entries until compilation so repeated languages remain detectable.
newtype Localized = Localized {translations :: NonEmpty (Language,Text)} deriving stock (Eq, Show)

localized :: NonEmpty (Language,Text) -> Localized
localized = Localized

data BlankPolicy = RequiredText | OptionalUsage deriving stock Eq

-- Check duplicates before selecting a language, including unused authored entries.
compileTranslation :: BlankPolicy -> Text -> Localized -> Either Text (Language -> Either Text Text)
compileTranslation policy path (Localized entries) = do
    table <- foldM insert Map.empty entries
    pure $ \cue -> case Map.lookup cue table of
        Nothing -> problem "missing" cue
        Just value | policy == RequiredText && T.null (T.strip value) -> problem "blank" cue
                   | otherwise -> Right value
  where
    insert table (cue,value)
        | Map.member cue table = problem "duplicate" cue
        | otherwise = Right (Map.insert cue value table)
    problem reason cue = Left (path <> ": " <> reason <> " translation in " <> languageTag cue)

data HelpEntry copy = HelpEntry { helpId :: Text, helpText :: copy, helpSteps :: [StepId] }
    deriving stock (Eq, Show)
