module Palaver.Db.Timestamp (floorToMicroseconds, currentTimestamp) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), diffTimeToPicoseconds, getCurrentTime, picosecondsToDiffTime)
import Data.Time.Format.ISO8601 qualified as Time

floorToMicroseconds :: UTCTime -> UTCTime
floorToMicroseconds (UTCTime day time) = UTCTime day (picosecondsToDiffTime (picos - picos `mod` 1000000))
  where picos = diffTimeToPicoseconds time

currentTimestamp :: IO Text
currentTimestamp = Text.pack . Time.iso8601Show <$> getCurrentTime
