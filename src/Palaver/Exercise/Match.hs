module Palaver.Exercise.Match (
    MatchSide (..), MatchFeedback (..), MatchState (..), emptyMatchState,
    matchSideText, parseMatchSide, matchFeedbackText, matchStateValue, readMatchState, chooseMatch,
) where

import Palaver.Types.Code (decodeCode, parseCode)
import Palaver.Learning.Problem (Problem (..))
import Control.Monad (unless)
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T

data MatchSide = MatchLeft | MatchRight deriving stock (Eq, Show, Enum, Bounded)
data MatchFeedback = MatchWaiting | MatchCorrect | MatchIncorrect deriving stock (Eq, Show, Enum, Bounded)
data MatchState = MatchState
    { matchSelected :: Maybe (MatchSide, Text)
    , matchCompleted :: [Text]
    , matchFeedback :: MatchFeedback
    } deriving stock (Eq, Show)

emptyMatchState :: MatchState
emptyMatchState = MatchState Nothing [] MatchWaiting

matchSideText :: MatchSide -> Text
matchSideText MatchLeft = "left"
matchSideText MatchRight = "right"

parseMatchSide :: Text -> Either Text MatchSide
parseMatchSide = maybe (Left "Unknown matching column") Right . parseCode matchSideText

matchFeedbackText :: MatchFeedback -> Text
matchFeedbackText MatchWaiting = "waiting"
matchFeedbackText MatchCorrect = "correct"
matchFeedbackText MatchIncorrect = "incorrect"

matchStateValue :: MatchState -> Value
matchStateValue state = object
    [ "selected" .= fmap (\(side,key) -> (matchSideText side,key)) (matchSelected state)
    , "completed" .= matchCompleted state
    , "feedback" .= matchFeedbackText (matchFeedback state)
    ]

readMatchState :: [Text] -> Value -> Either Text MatchState
readMatchState keys = first T.pack . parseEither (withObject "MatchState" $ \o -> do
    selected <- o .:? "selected" >>= traverse (\(side,key) ->
        (,key) <$> either (fail . T.unpack) pure (parseMatchSide side))
    completed <- o .: "completed"
    feedback <- o .: "feedback" >>= decodeCode "matching feedback" matchFeedbackText
    unless (all (`elem` keys) completed && completed == nub completed
        && maybe True (\(_,key) -> key `elem` keys && key `notElem` completed) selected)
        (fail "Matching state disagrees with its board")
    unless (case feedback of
        MatchWaiting -> selected /= Nothing || null completed
        MatchCorrect -> selected == Nothing && not (null completed)
        MatchIncorrect -> selected /= Nothing) (fail "Unreachable matching feedback")
    pure (MatchState selected completed feedback))

chooseMatch :: [Text] -> MatchSide -> Text -> MatchState -> Either Problem MatchState
chooseMatch keys side key state
    | key `notElem` keys = Left BadInput
    | key `elem` matchCompleted state = Right state
    | otherwise = Right $ case matchSelected state of
        Just (previous,chosen) | previous /= side ->
            if chosen == key
            then MatchState Nothing (matchCompleted state <> [key]) MatchCorrect
            else state{matchFeedback=MatchIncorrect}
        _ -> state{matchSelected=Just (side,key),matchFeedback=MatchWaiting}
