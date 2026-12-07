module Palaver.Exercise.Story (
    StoryState (..), StoryResponse (..), StoryAction (..), emptyStoryState,
    storyStateValue, readStoryState, storyActionValue, advanceStory,
    storyDisclosed, storyFinished, storyBeatAt,
) where

import Palaver.Learning.Problem (Problem (..))
import Control.Monad (unless, forM_)
import Data.Aeson
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.List (nub)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Story

data StoryState = StoryState {storyCursor :: Int, storyResponses :: Map Int StoryResponse}
    deriving stock (Eq, Show)
data StoryResponse = StoryResponse {storyTries :: [Text], storyRevealed :: Bool}
    deriving stock (Eq, Show)
-- Each action names the beat it applies to, so a repeated Continue request
-- can't skip a passage.
data StoryAction = ChooseStory Int Text | RevealStory Int | ContinueStory Int
    deriving stock (Eq, Show)

emptyStoryState :: StoryState
emptyStoryState = StoryState 0 Map.empty
storyBeatAt :: Story -> Int -> Maybe StoryBeat
storyBeatAt story index = lookup index (zip [0..] (NE.toList (storyPassages story)))
storyFinished :: Story -> StoryState -> Bool
storyFinished story state = storyCursor state == length (storyPassages story)
storyDisclosed :: Story -> StoryState -> Int -> Bool
storyDisclosed story state index = index <= storyCursor state && case storyBeatAt story index of
    Nothing -> False
    Just beat -> case storyAnswer beat of
        Nothing -> True
        Just answer -> case Map.lookup index (storyResponses state) of
            Just response -> storyRevealed response || answer `elem` storyTries response
            Nothing -> False

advanceStory :: Story -> StoryAction -> StoryState -> Either Problem StoryState
advanceStory story action state = do
    let index = case action of ChooseStory i _ -> i; RevealStory i -> i; ContinueStory i -> i
    beat <- maybe (Left BadInput) Right (storyBeatAt story index)
    case action of
        ChooseStory _ choice -> unless (maybe False (elem choice . blankChoices) (beatBlank beat)) (Left BadInput)
        RevealStory _ -> unless (beatBlank beat /= Nothing) (Left BadInput)
        ContinueStory _ -> pure ()
    unless (index <= storyCursor state) (Left ActivityConflict)
    if index < storyCursor state then pure state else case action of
        ContinueStory _ -> do
            unless (storyDisclosed story state index) (Left ActivityConflict)
            pure state{storyCursor=index+1}
        ChooseStory _ choice
            | storyDisclosed story state index -> pure state
            | otherwise -> pure (save index (\response -> response{storyTries=nub (storyTries response <> [choice])}))
        RevealStory _ -> pure (save index (\response -> response{storyRevealed=True}))
  where
    save index change = state{storyResponses=Map.alter (Just . change . maybe (StoryResponse [] False) id) index (storyResponses state)}

storyActionValue :: StoryAction -> Value
storyActionValue action = object $ case action of
    ChooseStory index choice -> ["action" .= ("choose" :: Text),"beat" .= index,"answer" .= choice]
    RevealStory index -> ["action" .= ("reveal" :: Text),"beat" .= index]
    ContinueStory index -> ["action" .= ("continue" :: Text),"beat" .= index]
storyStateValue :: StoryState -> Value
storyStateValue state = object ["cursor" .= storyCursor state
    ,"responses" .= [object ["beat" .= index,"tries" .= storyTries response,"revealed" .= storyRevealed response] | (index,response) <- Map.toAscList (storyResponses state)]]
readStoryState :: Story -> Value -> Either Text StoryState
readStoryState story = first T.pack . parseEither (withObject "StoryState" $ \o -> do
    cursor <- o .: "cursor"
    entries <- o .: "responses" >>= traverse (withObject "StoryResponse" $ \r -> (,) <$> r .: "beat" <*> (StoryResponse <$> r .: "tries" <*> r .: "revealed"))
    let state = StoryState cursor (Map.fromList entries)
    unless (cursor >= 0 && cursor <= length (storyPassages story) && length entries == Map.size (storyResponses state)) (fail "Invalid story cursor or duplicate answers")
    forM_ entries $ \(index,response) -> do
        choices <- case storyBeatAt story index >>= beatBlank of
            Just blank -> pure (blankChoices blank)
            Nothing -> fail "Saved answer is outside the story questions"
        let tries = storyTries response
            solved = storyAnswer =<< storyBeatAt story index
        unless (index <= cursor && tries == nub tries && all (`elem` choices) tries
            && (not (null tries) || storyRevealed response)
            && maybe True (\answer -> answer `notElem` take (length tries - 1) tries) solved)
            (fail "Invalid saved story choices")
    unless (all (storyDisclosed story state) [0..cursor-1]) (fail "Story cursor skipped an unanswered question")
    pure state)
