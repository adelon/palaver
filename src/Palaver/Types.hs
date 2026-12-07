module Palaver.Types (
    AttemptId (..),
    SessionId (..),
    LearnerId (..),
) where

import Data.String (IsString)
import Data.Text (Text)
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)

newtype AttemptId = AttemptId {unAttemptId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString)

newtype SessionId = SessionId {unSessionId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString)

newtype LearnerId = LearnerId {unLearnerId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, FromField, ToField)
