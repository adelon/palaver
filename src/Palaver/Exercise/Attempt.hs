module Palaver.Exercise.Attempt (
    AttemptSeed (..), freshAttemptSeed,
) where

import System.Random (randomIO)

newtype AttemptSeed = AttemptSeed {unAttemptSeed :: Int}
    deriving stock (Eq, Ord, Show)

freshAttemptSeed :: IO AttemptSeed
freshAttemptSeed = AttemptSeed <$> randomIO
