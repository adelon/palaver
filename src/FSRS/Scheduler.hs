module FSRS.Scheduler (
    reviewCard,
    previewReview,
    ReplayReview (..),
    replayReviews,
) where

import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Data.Word (Word32, Word64)
import FSRS.Model (initialFsrsState, nextFsrsState, reviewIntervalDays)
import FSRS.Types

reviewCard :: SchedulerConfig -> UTCTime -> Rating -> CardSchedule -> Either SchedulerError ScheduledReview
reviewCard config reviewedAt rating before = do
    validateReviewTime reviewedAt before
    after <-
        case scheduleReviewedCard before of
            Nothing -> reviewNewCard config reviewedAt rating
            Just reviewed -> reviewExistingCard config reviewedAt rating (schedulePhase before) reviewed
    pure
        ScheduledReview
            { scheduledReviewBefore = before
            , scheduledReviewRating = rating
            , scheduledReviewAt = reviewedAt
            , scheduledReviewAfter = after
            }

previewReview :: SchedulerConfig -> UTCTime -> CardSchedule -> Either SchedulerError (RatingOutcomes ScheduledReview)
previewReview config reviewedAt schedule =
    RatingOutcomes
        <$> reviewCard config reviewedAt Again schedule
        <*> reviewCard config reviewedAt Hard schedule
        <*> reviewCard config reviewedAt Good schedule
        <*> reviewCard config reviewedAt Easy schedule

data ReplayReview = ReplayReview
    { replayEventSequence :: !Word64
    , replayReviewedAt :: !UTCTime
    , replayRating :: !Rating
    }
    deriving stock (Eq, Show)

replayReviews :: SchedulerConfig -> [ReplayReview] -> Either SchedulerError (Maybe CardSchedule)
replayReviews _ [] = Right Nothing
replayReviews config reviews@(firstReview : _) = do
    validateReplaySequence reviews
    Just <$> foldReviews (newCard (replayReviewedAt firstReview)) reviews
  where
    foldReviews schedule [] = Right schedule
    foldReviews schedule (review : rest) = do
        applied <- reviewCard config (replayReviewedAt review) (replayRating review) schedule
        foldReviews (scheduledReviewAfter applied) rest

reviewNewCard :: SchedulerConfig -> UTCTime -> Rating -> Either SchedulerError CardSchedule
reviewNewCard config reviewedAt rating = do
    state <- mapModelError (initialFsrsState (schedulerParameters config) rating)
    reviewed <- mapScheduleError (mkReviewedCard state reviewedAt 1 0)
    nextSchedule config reviewedAt rating New reviewed

reviewExistingCard :: SchedulerConfig -> UTCTime -> Rating -> ReviewPhase -> ReviewedCard -> Either SchedulerError CardSchedule
reviewExistingCard config reviewedAt rating phase reviewed = do
    elapsedDays <- wholeElapsedDays (reviewedLastReviewAt reviewed) reviewedAt
    state <- mapModelError (nextFsrsState (schedulerParameters config) elapsedDays rating (reviewedFsrsState reviewed))
    reviewCount <- incrementReviewCount (reviewedReviewCount reviewed)
    let lapseCount =
            if phase == Review && rating == Again
                -- Cannot overflow: a ReviewedCard has lapseCount <= reviewCount, and
                -- incrementing reviewCount above succeeded.
                then reviewedLapseCount reviewed + 1
                else reviewedLapseCount reviewed
    nextReviewed <- mapScheduleError (mkReviewedCard state reviewedAt reviewCount lapseCount)
    nextSchedule config reviewedAt rating phase nextReviewed

nextSchedule :: SchedulerConfig -> UTCTime -> Rating -> ReviewPhase -> ReviewedCard -> Either SchedulerError CardSchedule
nextSchedule config reviewedAt rating phase reviewed =
    case (phase, rating) of
        (New, Again) -> learningDue (schedulerLearningStep config)
        (New, Hard) -> learningDue (schedulerLearningStep config * 1.5)
        (New, Good) -> reviewDue
        (New, Easy) -> reviewDue
        (Learning, Again) -> learningDue (schedulerLearningStep config)
        (Learning, Hard) -> learningDue (schedulerLearningStep config * 1.5)
        (Learning, Good) -> reviewDue
        (Learning, Easy) -> reviewDue
        (Review, Again) -> relearningDue (schedulerRelearningStep config)
        (Review, Hard) -> reviewDue
        (Review, Good) -> reviewDue
        (Review, Easy) -> reviewDue
        (Relearning, Again) -> relearningDue (schedulerRelearningStep config)
        (Relearning, Hard) -> relearningDue (schedulerRelearningStep config * 1.5)
        (Relearning, Good) -> reviewDue
        (Relearning, Easy) -> reviewDue
  where
    learningDue delay =
        mapScheduleError (mkLearningCard reviewed (addUTCTime delay reviewedAt))
    relearningDue delay =
        mapScheduleError (mkRelearningCard reviewed (addUTCTime delay reviewedAt))
    reviewDue = do
        intervalDays <-
            mapModelError
                ( reviewIntervalDays
                    (schedulerParameters config)
                    (schedulerDesiredRetention config)
                    (schedulerMaximumIntervalDays config)
                    (fsrsStability (reviewedFsrsState reviewed))
                )
        let dueAt = addUTCTime (fromIntegral intervalDays * nominalDay) reviewedAt
        mapScheduleError (mkReviewCard reviewed dueAt)

validateReviewTime :: UTCTime -> CardSchedule -> Either SchedulerError ()
validateReviewTime reviewedAt schedule =
    case scheduleReviewedCard schedule of
        Nothing
            | reviewedAt < scheduleDueAt schedule ->
                Left (ReviewBeforeCardCreation reviewedAt (scheduleDueAt schedule))
            | otherwise -> Right ()
        Just reviewed
            | reviewedAt < reviewedLastReviewAt reviewed ->
                Left (ReviewBeforePreviousReview reviewedAt (reviewedLastReviewAt reviewed))
            | otherwise -> Right ()

wholeElapsedDays :: UTCTime -> UTCTime -> Either SchedulerError Word32
wholeElapsedDays previous current
    | current < previous = Left (ReviewBeforePreviousReview current previous)
    | days > toInteger (maxBound :: Word32) = Left ElapsedDaysOverflow
    | otherwise = Right (fromInteger days)
  where
    elapsed = diffUTCTime current previous
    days = floor (toRational elapsed / toRational nominalDay)

incrementReviewCount :: Word32 -> Either SchedulerError Word32
incrementReviewCount count
    | count == maxBound = Left ReviewCountOverflow
    | otherwise = Right (count + 1)

validateReplaySequence :: [ReplayReview] -> Either SchedulerError ()
validateReplaySequence reviews =
    case reviews of
        [] -> Right ()
        [_] -> Right ()
        earlier : later : rest
            | replayEventSequence earlier < replayEventSequence later ->
                validateReplaySequence (later : rest)
            | otherwise -> Left ReplaySequenceNotIncreasing

mapModelError :: Either ModelError a -> Either SchedulerError a
mapModelError =
    either (Left . SchedulerModelError) Right

mapScheduleError :: Either ScheduleError a -> Either SchedulerError a
mapScheduleError =
    either (Left . SchedulerScheduleError) Right

nominalDay :: NominalDiffTime
nominalDay = 24 * 60 * 60
