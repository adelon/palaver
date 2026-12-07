module FSRS.Json (
    scheduleJsonLimitBytes,
    cardScheduleToJson,
    cardScheduleFromJson,
    canonicalTimestampText,
    canonicalTimestampFromText,
) where

import Control.Monad (unless)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import FSRS.Types

scheduleJsonLimitBytes :: Int
scheduleJsonLimitBytes = 32 * 1024

cardScheduleToJson :: CardSchedule -> Either Text Text
cardScheduleToJson schedule = do
    value <- scheduleJson schedule
    let bytes = LazyByteString.toStrict (Aeson.encode value)
    ensureSize bytes
    pure (Text.decodeUtf8 bytes)

cardScheduleFromJson :: Text -> Either Text CardSchedule
cardScheduleFromJson source = do
    let bytes = Text.encodeUtf8 source
    ensureSize bytes
    value <- firstText (Aeson.eitherDecodeStrict' bytes)
    firstText (Aeson.parseEither parseSchedule value)

scheduleJson :: CardSchedule -> Either Text Aeson.Value
scheduleJson schedule = do
    reviewed <- maybe (Left "NewCard is transient and cannot be persisted.") Right (scheduleReviewedCard schedule)
    dueAt <- canonicalTimestampText (scheduleDueAt schedule)
    lastReviewAt <- canonicalTimestampText (reviewedLastReviewAt reviewed)
    let state = reviewedFsrsState reviewed
        phase :: Text
        phase = case schedulePhase schedule of
            New -> "new"
            Learning -> "learning"
            Review -> "review"
            Relearning -> "relearning"
    pure $ Aeson.object
        [ "phase" Aeson..= phase
        , "stability" Aeson..= stabilityValue (fsrsStability state)
        , "difficulty" Aeson..= difficultyValue (fsrsDifficulty state)
        , "dueAt" Aeson..= dueAt
        , "lastReviewAt" Aeson..= lastReviewAt
        , "reviewCount" Aeson..= reviewedReviewCount reviewed
        , "lapseCount" Aeson..= reviewedLapseCount reviewed
        ]

parseSchedule :: Aeson.Value -> Aeson.Parser CardSchedule
parseSchedule = Aeson.withObject "CardSchedule" $ \object -> do
    requireExactFields scheduleFields object
    phase <- object Aeson..: "phase"
    makeSchedule <- case phase :: Text of
        "learning" -> pure mkLearningCard
        "review" -> pure mkReviewCard
        "relearning" -> pure mkRelearningCard
        _ -> fail ("unknown persisted schedule phase: " <> Text.unpack phase)
    reviewed <- parseReviewedCard object
    dueAt <- object Aeson..: "dueAt" >>= parseCanonicalTimestamp
    parseScheduleResult (makeSchedule reviewed dueAt)

parseReviewedCard :: Aeson.Object -> Aeson.Parser ReviewedCard
parseReviewedCard object = do
    stability <- object Aeson..: "stability"
    difficulty <- object Aeson..: "difficulty"
    state <- parseModelResult (mkFsrs6State stability difficulty)
    lastReviewAt <- object Aeson..: "lastReviewAt" >>= parseCanonicalTimestamp
    reviewCount <- object Aeson..: "reviewCount"
    lapseCount <- object Aeson..: "lapseCount"
    parseScheduleResult (mkReviewedCard state lastReviewAt reviewCount lapseCount)

requireExactFields :: Set.Set Text -> Aeson.Object -> Aeson.Parser ()
requireExactFields expected object =
    unless (actual == expected) $
        fail
            ( "schedule fields differ; expected "
                <> show (Set.toAscList expected)
                <> ", got "
                <> show (Set.toAscList actual)
            )
  where
    actual = Set.fromList (map (Key.toText) (KeyMap.keys object))

scheduleFields :: Set.Set Text
scheduleFields = Set.fromList ["phase", "stability", "difficulty", "dueAt", "lastReviewAt", "reviewCount", "lapseCount"]

canonicalTimestampText :: UTCTime -> Either Text Text
canonicalTimestampText timestamp =
    if parsed == Just timestamp
        then Right rendered
        else Left "schedule timestamps must be canonicalized to microseconds before encoding"
  where
    rendered = Text.pack (formatTime defaultTimeLocale timestampFormat timestamp)
    parsed = parseTimeM True defaultTimeLocale timestampParseFormat (Text.unpack rendered)

parseCanonicalTimestamp :: Text -> Aeson.Parser UTCTime
parseCanonicalTimestamp source =
    either (fail . Text.unpack) pure (canonicalTimestampFromText source)

canonicalTimestampFromText :: Text -> Either Text UTCTime
canonicalTimestampFromText source =
    case parseTimeM True defaultTimeLocale timestampParseFormat (Text.unpack source) of
        Just timestamp
            | Text.pack (formatTime defaultTimeLocale timestampFormat timestamp) == source -> Right timestamp
        _ -> Left "timestamp must be RFC 3339 UTC with exactly six fractional digits"

timestampFormat :: String
timestampFormat = "%Y-%m-%dT%H:%M:%S%6QZ"

timestampParseFormat :: String
timestampParseFormat = "%Y-%m-%dT%H:%M:%S%QZ"

parseModelResult :: Either ModelError a -> Aeson.Parser a
parseModelResult =
    either (fail . show) pure

parseScheduleResult :: Either ScheduleError a -> Aeson.Parser a
parseScheduleResult =
    either (fail . show) pure

ensureSize :: ByteString.ByteString -> Either Text ()
ensureSize bytes
    | ByteString.length bytes > scheduleJsonLimitBytes = Left "schedule JSON exceeds 32 KiB"
    | otherwise = Right ()

firstText :: Either String a -> Either Text a
firstText =
    either (Left . Text.pack) Right
