{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Palaver.GF.Types (
    ConcreteName (..),
    RootCat (..),
    GFExpr (..),
    GFError (..),
    GFRecognition (..),
    GFRejection (..),
    GFRecognitionLimit (..),
) where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

data GFRecognition
    = ExpectedTreeFound
    | OtherInterpretations
    | InputRejected GFRejection
    | RecognitionLimited GFRecognitionLimit
    deriving stock (Eq, Show, Generic)
    deriving anyclass (NFData)

data GFRejection = FailedToParse | IncompleteInput
    deriving stock (Eq, Show, Generic)
    deriving anyclass (NFData)

data GFRecognitionLimit = TreeLimit | TimeLimit
    deriving stock (Eq, Show, Generic)
    deriving anyclass (NFData)

newtype ConcreteName = ConcreteName {unConcreteName :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (NFData)

newtype RootCat = RootCat {unRootCat :: Text}
    deriving stock (Eq, Ord, Show)

newtype GFExpr = GFExpr {unGFExpr :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (NFData, ToJSON)

newtype GFError = GFError {unGFError :: Text}
    deriving stock (Eq, Show)
    deriving newtype (NFData)
