module Palaver.GF.Inventory (Candidate (..), inventory) where

import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Grammar (Grammar, grammarPGF)
import PGF qualified

data Candidate = Candidate
    { candidateFunction :: !Text
    , candidateCategory :: !Text
    , candidateSupported :: !Bool
    } deriving stock (Eq, Show)

approvedCategory :: Text -> Bool
approvedCategory category = category `elem` ["N", "A", "V", "V2", "Adv", "BasicPhrase"]

inventory :: Grammar -> [Candidate]
inventory grammar = sortOn candidateFunction
    [ Candidate (T.pack (PGF.showCId symbol)) category (null args && null indices && approvedCategory category)
    | symbol <- PGF.functions pgf
    , Just typ <- [PGF.functionType pgf symbol]
    , let (args, root, indices) = PGF.unType typ
          category = T.pack (PGF.showCId root)
    ]
  where pgf = grammarPGF grammar
