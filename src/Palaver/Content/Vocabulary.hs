module Palaver.Content.Vocabulary (
    VocabId (..), vocabKey, parseVocabKey, lexical, StudyItem (..), PresentedItem (..), presentItem, itemCategory, referenceFor, ArticleFrame, articleFrame, articleChoices, nounArticleTree,
) where

import Palaver.Language (Language (..), languageTag)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Types.Slug (isSafeSlug)
import PGF qualified
import Palaver.GF.Grammar (Grammar, CheckedExpr, checkedCategory, definiteNoun, indefiniteNoun)
import Palaver.GF.Resources (GrammarId)

data VocabId = LexicalItem Text | NamedItem Text
    deriving stock (Eq, Ord, Show)
lexical :: Text -> VocabId
lexical = LexicalItem
vocabKey :: VocabId -> Text
vocabKey (LexicalItem symbol) = "lexical:" <> symbol
vocabKey (NamedItem ident) = "named:" <> ident
parseVocabKey :: Text -> Either Text VocabId
parseVocabKey key
    | Just symbol <- T.stripPrefix "lexical:" key
    , Just cid <- PGF.readCId (T.unpack symbol), T.pack (PGF.showCId cid) == symbol = Right (LexicalItem symbol)
    | Just ident <- T.stripPrefix "named:" key, isSafeSlug ident = Right (NamedItem ident)
    | otherwise = Left "Invalid vocabulary identity"

data StudyItem = StudyItem
    { itemId :: !VocabId
    , itemGrammar :: !GrammarId
    , itemExpression :: !CheckedExpr
    , itemReferences :: !(Map Language [Text])
    -- Shown on study cards. German and Swedish nouns include their article
    -- ("der Hund", "en bil"); itemReferences keep the bare citation forms.
    , itemStudyForm :: !Text
    , itemPronunciation :: !(Maybe Text)
    , itemIntent :: !(Map Language Text)
    } deriving stock (Eq, Show)

itemCategory :: StudyItem -> Text
itemCategory = checkedCategory . itemExpression

referenceFor :: Language -> StudyItem -> Either Text Text
referenceFor language item = case Map.lookup language (itemReferences item) of
    Just (value:_) -> Right value
    _ -> Left ("Missing reference for " <> vocabKey (itemId item) <> " / " <> languageTag language)

data PresentedItem = PresentedItem { presentedItem :: StudyItem, learnerReference :: Text }
    deriving stock (Eq, Show)

presentItem :: Language -> StudyItem -> Either Text PresentedItem
presentItem cue item = PresentedItem item <$> referenceFor cue item

-- The phrase that teaches a noun's gender. German uses the definite article
-- (der/die/das), since "ein" doesn't distinguish masculine from neuter;
-- Swedish uses the indefinite article (en/ett).
data ArticleFrame = GermanDefinite | SwedishIndefinite

articleFrame :: Language -> Maybe ArticleFrame
articleFrame German = Just GermanDefinite
articleFrame Swedish = Just SwedishIndefinite
articleFrame _ = Nothing

articleChoices :: ArticleFrame -> [Text]
articleChoices GermanDefinite = ["der","die","das"]
articleChoices SwedishIndefinite = ["en","ett"]

nounArticleTree :: ArticleFrame -> Grammar -> CheckedExpr -> Either Text CheckedExpr
nounArticleTree GermanDefinite = definiteNoun
nounArticleTree SwedishIndefinite = indefiniteNoun
