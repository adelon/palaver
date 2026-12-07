module Palaver.Web.Learning.View.Matching (matchingPanel) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Palaver.Exercise.Task (MatchBoard (..), MatchPair (..))
import Lucid.Base (makeAttributes)
import Palaver.Copy
import Palaver.Exercise.Match (matchSideText, MatchFeedback(MatchIncorrect, MatchWaiting, MatchCorrect), MatchSide(..), MatchState(matchFeedback, matchSelected, matchCompleted))
import Palaver.Language (languageTag, Language)
import Palaver.Types (AttemptId(..))
import Palaver.Web.Html.Layout
import Palaver.Web.Learning.View.Controls (hidden, exerciseForm)
import Palaver.Web.Routes

matchingPanel :: Text -> AttemptId -> Language -> Language -> MatchBoard -> MatchState -> Html ()
matchingPanel csrf aid cue target board state = div_ [lang_ (languageTag cue)] $ do
    h1_ (toHtml (uiText cue UiMatchTitle))
    p_ [class_ "match-help"] (toHtml (uiText cue UiMatchInstruction))
    let remaining entries = [key | (key,_) <- entries,key `notElem` matchCompleted state]
        nextSide = case matchSelected state of Just (MatchLeft,_) -> MatchRight; _ -> MatchLeft
        column :: MatchSide -> Language -> [(Text,Text)] -> Html ()
        column side language entries = section_ [class_ "match-column"] $ do
            h2_ (toHtml (languageName cue language))
            div_ [class_ "match-items"] $ forM_ (zip [1 :: Int ..] entries) $ \(index,(key,label)) -> do
                let matched = key `elem` matchCompleted state
                    selected = matchSelected state == Just (side,key)
                    focus = side == nextSide && take 1 (remaining entries) == [key]
                    number = T.pack (show index)
                exerciseForm csrf (routePath (AttemptSubmitRoute aid)) $ do
                    hidden "side" (matchSideText side)
                    button_ ([type_ "submit",name_ "item",value_ key
                        ,class_ ("match-item" <> if matched then " match-item--matched" else if selected then " match-item--selected" else "")
                        ,makeAttributes "aria-pressed" (if selected then "true" else "false")
                        ,ariaDescribedby_ "exercise-feedback",data_ "match-side" (matchSideText side),data_ "shortcut" number]
                        <> [disabled_ "disabled" | matched]
                        <> (if focus then [data_ "focus-after-swap" "",autofocus_] else [])) $ do
                            span_ [class_ "match-item__label",lang_ (languageTag language)] (toHtml label)
                            if matched
                                then do
                                    span_ [class_ "match-item__state",makeAttributes "aria-hidden" "true"] "✓"
                                    span_ [class_ "visually-hidden"] (toHtml (uiText cue UiMatched))
                                else span_ [class_ "match-shortcut",makeAttributes "aria-hidden" "true"] (toHtml number)
    div_ [class_ "match-board"] $ do
        column MatchLeft cue [(matchKey pair,matchCueExpression pair) | pair <- pairs]
        column MatchRight target [(key,matchTargetExpression pair) | key <- matchRightOrder board,pair <- pairs,matchKey pair == key]
    p_ [id_ "exercise-feedback",roleAttr_ "status",ariaLive_ "polite"
        ,class_ ("feedback " <> case matchFeedback state of MatchIncorrect -> "feedback--incorrect"; MatchCorrect -> "feedback--correct"; MatchWaiting -> "feedback--neutral")] $ do
            toHtml (T.pack (show (length (matchCompleted state))) <> " / " <> T.pack (show (length pairs)))
            case matchFeedback state of
                MatchWaiting -> mempty
                MatchCorrect -> toHtml (" · " <> uiText cue UiMatchCorrect)
                MatchIncorrect -> toHtml (" · " <> uiText cue UiMatchIncorrect)
    p_ [class_ "match-help match-keyboard"] (toHtml (uiText cue UiMatchKeyboard))
  where pairs = matchPairs board
