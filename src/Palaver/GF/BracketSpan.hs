module Palaver.GF.BracketSpan (
    TokenSpan (..),
    detectSpanInBracketed,
) where

import Control.DeepSeq (NFData (rnf))
import qualified Data.Text as Text
import Data.Text (Text)
import Palaver.GF.Types (GFError (..))
import qualified PGF

data TokenSpan = TokenSpan
    { spanStartToken :: Int
    , spanEndToken :: Int
    }
    deriving stock (Eq, Show)

instance NFData TokenSpan where
    rnf (TokenSpan start end) = rnf start `seq` rnf end

detectSpanInBracketed :: PGF.Expr -> [PGF.BracketedString] -> Either GFError TokenSpan
detectSpanInBracketed target bracketed =
    case collectMatchingSpans (exprKey target) 0 bracketed of
        ([], _) ->
            Left (GFError ("No bracketed span matched expression " <> Text.pack (PGF.showExpr [] target)))
        ([span_], _) ->
            Right span_
        (spans, _) ->
            Left
                ( GFError
                    ( "Ambiguous bracketed span for expression "
                        <> Text.pack (PGF.showExpr [] target)
                        <> ": "
                        <> Text.intercalate ", " (map spanText spans)
                    )
                )

collectMatchingSpans :: Text -> Int -> [PGF.BracketedString] -> ([TokenSpan], Int)
collectMatchingSpans targetKey start nodes =
    foldl step ([], start) nodes
  where
    step (spans, offset) node =
        let (nodeSpans, nextOffset) = collectNodeSpans targetKey offset node
         in (spans <> nodeSpans, nextOffset)

collectNodeSpans :: Text -> Int -> PGF.BracketedString -> ([TokenSpan], Int)
collectNodeSpans _ start (PGF.Leaf _) =
    ([], start + 1)
collectNodeSpans targetKey start (PGF.Bracket _ _ _ _ _ exprs children) =
    let (childSpans, end) = collectMatchingSpans targetKey start children
        ownSpan = TokenSpan start end
        ownSpans =
            [ownSpan | end > start && any ((== targetKey) . exprKey) exprs]
     in (ownSpans <> childSpans, end)

exprKey :: PGF.Expr -> Text
exprKey =
    Text.pack . PGF.showExpr []

spanText :: TokenSpan -> Text
spanText span_ =
    Text.pack (show (spanStartToken span_)) <> ".." <> Text.pack (show (spanEndToken span_))
