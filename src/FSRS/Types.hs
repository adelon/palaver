module FSRS.Types (
    Rating (..),
    allRatings,
    ratingGrade,
    ratingFromGrade,
    Stability,
    mkStability,
    stabilityValue,
    Difficulty,
    mkDifficulty,
    difficultyValue,
    Retrievability,
    mkRetrievability,
    retrievabilityValue,
    DesiredRetention,
    mkDesiredRetention,
    desiredRetentionValue,
    Fsrs6State,
    mkFsrs6State,
    fsrsStability,
    fsrsDifficulty,
    FsrsParameters,
    mkFsrsParameters,
    defaultFsrsParameters,
    fsrsParameterAt,
    fsrsParameterValues,
    ModelError (..),
    ReviewedCard,
    mkReviewedCard,
    reviewedFsrsState,
    reviewedLastReviewAt,
    reviewedReviewCount,
    reviewedLapseCount,
    ReviewPhase (..),
    CardSchedule,
    newCard,
    mkLearningCard,
    mkReviewCard,
    mkRelearningCard,
    schedulePhase,
    scheduleDueAt,
    scheduleReviewedCard,
    ScheduleError (..),
    SchedulerConfigId (..),
    SchedulerConfig,
    palaverSchedulerConfigV1,
    schedulerConfigId,
    schedulerParameters,
    schedulerDesiredRetention,
    schedulerLearningStep,
    schedulerRelearningStep,
    schedulerMaximumIntervalDays,
    ScheduledReview (..),
    RatingOutcomes (..),
    SchedulerError (..),
) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime)
import Data.Word (Word32)

data Rating = Again | Hard | Good | Easy
    deriving stock (Eq, Ord, Show, Bounded)

allRatings :: NonEmpty Rating
allRatings = Again :| [Hard, Good, Easy]

ratingGrade :: Rating -> Int
ratingGrade rating =
    case rating of
        Again -> 1
        Hard -> 2
        Good -> 3
        Easy -> 4

ratingFromGrade :: Int -> Maybe Rating
ratingFromGrade grade =
    case grade of
        1 -> Just Again
        2 -> Just Hard
        3 -> Just Good
        4 -> Just Easy
        _ -> Nothing

newtype Stability = Stability {stabilityValue :: Double}
    deriving stock (Eq, Ord, Show)

mkStability :: Double -> Either ModelError Stability
mkStability value
    | not (isFinite value) = Left (NonFiniteValue "stability")
    | value < minimumStability = Left (ValueBelowMinimum "stability" value minimumStability)
    | otherwise = Right (Stability value)

newtype Difficulty = Difficulty {difficultyValue :: Double}
    deriving stock (Eq, Ord, Show)

mkDifficulty :: Double -> Either ModelError Difficulty
mkDifficulty value
    | not (isFinite value) = Left (NonFiniteValue "difficulty")
    | value < minimumDifficulty || value > maximumDifficulty =
        Left (ValueOutOfRange "difficulty" value minimumDifficulty maximumDifficulty)
    | otherwise = Right (Difficulty value)

newtype Retrievability = Retrievability {retrievabilityValue :: Double}
    deriving stock (Eq, Ord, Show)

mkRetrievability :: Double -> Either ModelError Retrievability
mkRetrievability value
    | not (isFinite value) = Left (NonFiniteValue "retrievability")
    | value < 0 || value > 1 = Left (ValueOutOfRange "retrievability" value 0 1)
    | otherwise = Right (Retrievability value)

newtype DesiredRetention = DesiredRetention {desiredRetentionValue :: Double}
    deriving stock (Eq, Ord, Show)

mkDesiredRetention :: Double -> Either ModelError DesiredRetention
mkDesiredRetention value
    | not (isFinite value) = Left (NonFiniteValue "desired retention")
    | value <= 0 || value >= 1 = Left (ValueOutOfRange "desired retention" value 0 1)
    | otherwise = Right (DesiredRetention value)

data Fsrs6State = Fsrs6State
    { fsrsStability :: !Stability
    , fsrsDifficulty :: !Difficulty
    }
    deriving stock (Eq, Show)

mkFsrs6State :: Double -> Double -> Either ModelError Fsrs6State
mkFsrs6State stability difficulty =
    Fsrs6State <$> mkStability stability <*> mkDifficulty difficulty

newtype FsrsParameters = FsrsParameters {fsrsParameterValues :: [Double]}
    deriving stock (Eq, Show)

mkFsrsParameters :: [Double] -> Either ModelError FsrsParameters
mkFsrsParameters values
    | length values /= length parameterBounds =
        Left (ParameterCountMismatch (length parameterBounds) (length values))
    | otherwise = do
        traverse_ validateParameter (zip3 [0 ..] values parameterBounds)
        pure (FsrsParameters values)
  where
    validateParameter (index, value, (lower, upper))
        | not (isFinite value) = Left (ParameterNonFinite index)
        | value < lower || value > upper = Left (ParameterOutOfRange index value lower upper)
        | otherwise = Right ()

defaultFsrsParameters :: FsrsParameters
defaultFsrsParameters =
    FsrsParameters
        [ 0.212
        , 1.2931
        , 2.3065
        , 8.2956
        , 6.4133
        , 0.8334
        , 3.0194
        , 0.001
        , 1.8722
        , 0.1666
        , 0.796
        , 1.4835
        , 0.0614
        , 0.2629
        , 1.6483
        , 0.6014
        , 1.8729
        , 0.5425
        , 0.0912
        , 0.0658
        , 0.1542
        ]

fsrsParameterAt :: FsrsParameters -> Int -> Maybe Double
fsrsParameterAt parameters index
    | index < 0 = Nothing
    | otherwise =
        case drop index (fsrsParameterValues parameters) of
            value : _ -> Just value
            [] -> Nothing

data ModelError
    = ParameterCountMismatch !Int !Int
    | ParameterNonFinite !Int
    | ParameterOutOfRange !Int !Double !Double !Double
    | NonFiniteValue !Text
    | ValueOutOfRange !Text !Double !Double !Double
    | ValueBelowMinimum !Text !Double !Double
    | MissingParameter !Int
    | NonFiniteComputation !Text
    | MaximumIntervalZero
    deriving stock (Eq, Show)

data ReviewedCard = ReviewedCard
    { reviewedFsrsState :: !Fsrs6State
    , reviewedLastReviewAt :: !UTCTime
    , reviewedReviewCount :: !Word32
    , reviewedLapseCount :: !Word32
    }
    deriving stock (Eq, Show)

mkReviewedCard :: Fsrs6State -> UTCTime -> Word32 -> Word32 -> Either ScheduleError ReviewedCard
mkReviewedCard state lastReviewAt reviewCount lapseCount
    | reviewCount == 0 = Left ReviewCountZero
    | lapseCount > reviewCount = Left (LapseCountExceedsReviewCount lapseCount reviewCount)
    | otherwise =
        Right
            ReviewedCard
                { reviewedFsrsState = state
                , reviewedLastReviewAt = lastReviewAt
                , reviewedReviewCount = reviewCount
                , reviewedLapseCount = lapseCount
                }

data ReviewPhase
    = New
    | Learning
    | Review
    | Relearning
    deriving stock (Eq, Ord, Show)

data CardSchedule
    = NewCard !UTCTime
    | LearningCard !ReviewedCard !UTCTime
    | ReviewCard !ReviewedCard !UTCTime
    | RelearningCard !ReviewedCard !UTCTime
    deriving stock (Eq, Show)

newCard :: UTCTime -> CardSchedule
newCard = NewCard

mkLearningCard :: ReviewedCard -> UTCTime -> Either ScheduleError CardSchedule
mkLearningCard reviewed dueAt = do
    validateDueAt reviewed dueAt
    pure (LearningCard reviewed dueAt)

mkReviewCard :: ReviewedCard -> UTCTime -> Either ScheduleError CardSchedule
mkReviewCard reviewed dueAt = do
    validateDueAt reviewed dueAt
    pure (ReviewCard reviewed dueAt)

mkRelearningCard :: ReviewedCard -> UTCTime -> Either ScheduleError CardSchedule
mkRelearningCard reviewed dueAt = do
    validateDueAt reviewed dueAt
    pure (RelearningCard reviewed dueAt)

schedulePhase :: CardSchedule -> ReviewPhase
schedulePhase schedule =
    case schedule of
        NewCard _ -> New
        LearningCard {} -> Learning
        ReviewCard {} -> Review
        RelearningCard {} -> Relearning

scheduleDueAt :: CardSchedule -> UTCTime
scheduleDueAt schedule =
    case schedule of
        NewCard dueAt -> dueAt
        LearningCard _ dueAt -> dueAt
        ReviewCard _ dueAt -> dueAt
        RelearningCard _ dueAt -> dueAt

scheduleReviewedCard :: CardSchedule -> Maybe ReviewedCard
scheduleReviewedCard schedule =
    case schedule of
        NewCard _ -> Nothing
        LearningCard reviewed _ -> Just reviewed
        ReviewCard reviewed _ -> Just reviewed
        RelearningCard reviewed _ -> Just reviewed

data ScheduleError
    = ReviewCountZero
    | LapseCountExceedsReviewCount !Word32 !Word32
    | DueBeforeLastReview !UTCTime !UTCTime
    deriving stock (Eq, Show)

newtype SchedulerConfigId = SchedulerConfigId {schedulerConfigIdText :: Text}
    deriving stock (Eq, Ord, Show)

data SchedulerConfig = SchedulerConfig
    { schedulerConfigId :: !SchedulerConfigId
    , schedulerParameters :: !FsrsParameters
    , schedulerDesiredRetention :: !DesiredRetention
    , schedulerLearningStep :: !NominalDiffTime
    , schedulerRelearningStep :: !NominalDiffTime
    , schedulerMaximumIntervalDays :: !Word32
    }
    deriving stock (Eq, Show)

palaverSchedulerConfigV1 :: SchedulerConfig
palaverSchedulerConfigV1 =
    SchedulerConfig
        { schedulerConfigId = SchedulerConfigId "fsrs-palaver-v1"
        , schedulerParameters = defaultFsrsParameters
        , schedulerDesiredRetention = DesiredRetention 0.9
        , schedulerLearningStep = 10 * 60
        , schedulerRelearningStep = 10 * 60
        , schedulerMaximumIntervalDays = 36500
        }

data ScheduledReview = ScheduledReview
    { scheduledReviewBefore :: !CardSchedule
    , scheduledReviewRating :: !Rating
    , scheduledReviewAt :: !UTCTime
    , scheduledReviewAfter :: !CardSchedule
    }
    deriving stock (Eq, Show)

data RatingOutcomes a = RatingOutcomes
    { againOutcome :: !a
    , hardOutcome :: !a
    , goodOutcome :: !a
    , easyOutcome :: !a
    }
    deriving stock (Eq, Show)

data SchedulerError
    = SchedulerModelError !ModelError
    | SchedulerScheduleError !ScheduleError
    | ReviewBeforeCardCreation !UTCTime !UTCTime
    | ReviewBeforePreviousReview !UTCTime !UTCTime
    | ElapsedDaysOverflow
    | ReviewCountOverflow
    | ReplaySequenceNotIncreasing
    deriving stock (Eq, Show)

minimumStability :: Double
minimumStability = 0.001

minimumDifficulty :: Double
minimumDifficulty = 1

maximumDifficulty :: Double
maximumDifficulty = 10

parameterBounds :: [(Double, Double)]
parameterBounds =
    zip
        [ 0.001, 0.001, 0.001, 0.001, 1, 0.001, 0.001
        , 0.001, 0, 0, 0.001, 0.001, 0.001, 0.001
        , 0, 0, 1, 0, 0, 0, 0.1
        ]
        [ 100, 100, 100, 100, 10, 4, 4
        , 0.75, 4.5, 0.8, 3.5, 5, 0.25, 0.9
        , 4, 1, 6, 2, 2, 0.8, 0.8
        ]

validateDueAt :: ReviewedCard -> UTCTime -> Either ScheduleError ()
validateDueAt reviewed dueAt
    | dueAt < reviewedLastReviewAt reviewed =
        Left (DueBeforeLastReview dueAt (reviewedLastReviewAt reviewed))
    | otherwise = Right ()

isFinite :: Double -> Bool
isFinite value =
    not (isNaN value || isInfinite value)
