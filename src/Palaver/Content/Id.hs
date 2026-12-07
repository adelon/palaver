module Palaver.Content.Id (CourseId (..), UnitId (..), LessonId (..), StepId (..), parseCourseId, parseUnitId, parseLessonId, parseStepId) where

import Data.Aeson (FromJSON (..), ToJSON, ToJSONKey, withText)
import Data.Text qualified as T
import Palaver.Types.Slug (isSafeSlug)
import Data.String (IsString)
import Data.Text (Text)
import Database.SQLite.Simple.ToField (ToField)

newtype CourseId = CourseId {unCourseId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, ToJSON, ToJSONKey, ToField)

newtype UnitId = UnitId {unUnitId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, ToJSON, ToJSONKey, ToField)

newtype LessonId = LessonId {unLessonId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, ToJSON, ToJSONKey, ToField)

newtype StepId = StepId {unStepId :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, ToJSON, ToJSONKey, ToField)

parseCourseId :: Text -> Either Text CourseId
parseCourseId value
    | isSafeSlug value = Right (CourseId value)
    | otherwise = Left "Invalid course identity"

parseUnitId :: Text -> Either Text UnitId
parseUnitId value
    | isSafeSlug value = Right (UnitId value)
    | otherwise = Left "Invalid unit identity"

instance FromJSON UnitId where
    parseJSON = withText "UnitId" (either (fail . T.unpack) pure . parseUnitId)

parseLessonId :: Text -> Either Text LessonId
parseLessonId value
    | isSafeSlug value = Right (LessonId value)
    | otherwise = Left "Invalid lesson identity"

instance FromJSON LessonId where
    parseJSON = withText "LessonId" (either (fail . T.unpack) pure . parseLessonId)

parseStepId :: Text -> Either Text StepId
parseStepId value
    | all isSafeSlug (T.splitOn ":" value) = Right (StepId value)
    | otherwise = Left "Invalid step identity"

instance FromJSON StepId where
    parseJSON = withText "StepId" (either (fail . T.unpack) pure . parseStepId)
