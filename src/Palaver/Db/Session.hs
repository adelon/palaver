module Palaver.Db.Session (
    CsrfToken (..),
    StoredSession (..),
    insertSession,
    getOrCreateSession,
) where

import Data.Text (Text)
import Database.SQLite.Simple qualified as SQLite
import Palaver.Db.Connection (withImmediateTransaction)
import Palaver.Db.Timestamp (currentTimestamp)
import Palaver.Random (freshId)
import Palaver.Types (LearnerId (..), SessionId (..))

newtype CsrfToken = CsrfToken {unCsrfToken :: Text}
    deriving stock (Eq, Ord, Show)

data StoredSession = StoredSession
    { storedSessionId :: SessionId
    , storedCsrfToken :: CsrfToken
    , storedSessionLearnerId :: LearnerId
    }
    deriving stock (Eq, Show)

instance SQLite.FromRow StoredSession where
    fromRow = StoredSession <$> (SessionId <$> SQLite.field) <*> (CsrfToken <$> SQLite.field) <*> SQLite.field

insertSession :: SQLite.Connection -> Text -> StoredSession -> IO ()
insertSession conn now (StoredSession sid csrf learner) =
    SQLite.execute conn "INSERT INTO browser_sessions (session_id, csrf_token, created_at, last_seen_at, learner_id) VALUES (?, ?, ?, ?, ?)"
        (unSessionId sid, unCsrfToken csrf, now, now, learner)

getOrCreateSession :: SQLite.Connection -> Maybe SessionId -> IO StoredSession
getOrCreateSession conn requested = withImmediateTransaction conn $ do
    now <- currentTimestamp
    rows <- case requested of
        Nothing -> pure []
        Just sid -> SQLite.query conn "SELECT session_id, csrf_token, learner_id FROM browser_sessions WHERE session_id = ?"
            (SQLite.Only (unSessionId sid))
    case rows of
        session : _ -> do
            SQLite.execute conn "UPDATE browser_sessions SET last_seen_at = ? WHERE session_id = ?"
                (now, unSessionId (storedSessionId session))
            pure session
        [] -> do
            sid <- SessionId <$> freshId
            csrf <- CsrfToken <$> freshId
            learner <- LearnerId <$> freshId
            let session = StoredSession sid csrf learner
            SQLite.execute conn "INSERT INTO learners (learner_id, created_at, last_seen_at) VALUES (?, ?, ?)" (learner, now, now)
            insertSession conn now session
            pure session
