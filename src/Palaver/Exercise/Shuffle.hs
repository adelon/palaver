module Palaver.Exercise.Shuffle (
    shuffle, choose, withSeeds, splitSeed,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Traversable (mapAccumL)
import Palaver.Exercise.Attempt (AttemptSeed (..))
import System.Random (mkStdGen, uniform, uniformR)
import System.Random.Shuffle (shuffle')

shuffle :: AttemptSeed -> [a] -> [a]
shuffle _ [] = []
shuffle (AttemptSeed seed) xs = shuffle' xs (length xs) (mkStdGen seed)

choose :: AttemptSeed -> NonEmpty a -> a
choose (AttemptSeed seed) xs = xs NE.!! index
  where (index, _) = uniformR (0, NE.length xs - 1) (mkStdGen seed)

withSeeds :: Traversable t => AttemptSeed -> t a -> t (a, AttemptSeed)
withSeeds (AttemptSeed seed) = snd . mapAccumL draw (mkStdGen seed)
  where
    draw gen x = let (n, next) = uniform gen in (next, (x, AttemptSeed n))

splitSeed :: AttemptSeed -> (AttemptSeed, AttemptSeed)
splitSeed (AttemptSeed seed) = (AttemptSeed left, AttemptSeed right)
  where ((left, right), _) = uniform (mkStdGen seed)
