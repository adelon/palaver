module Palaver.Types.Code (parseCode, parseCodeFrom, decodeCode) where

import Data.List (find)

-- A closed vocabulary is parsed by printing each candidate, so every code
-- has exactly one spelling: the printer's.
parseCode :: (Enum a, Bounded a, Eq code) => (a -> code) -> code -> Maybe a
parseCode = parseCodeFrom [minBound .. maxBound]

parseCodeFrom :: Eq code => [a] -> (a -> code) -> code -> Maybe a
parseCodeFrom candidates render raw = find ((== raw) . render) candidates

decodeCode :: (MonadFail m, Enum a, Bounded a, Eq code) => String -> (a -> code) -> code -> m a
decodeCode vocabulary render = maybe (fail ("Unknown " <> vocabulary)) pure . parseCode render
