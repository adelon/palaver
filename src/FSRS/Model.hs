module FSRS.Model (
    initialFsrsState,
    nextFsrsState,
    reviewIntervalDays,
) where

import Data.Text (Text)
import Data.Word (Word32)
import FSRS.Types

initialFsrsState :: FsrsParameters -> Rating -> Either ModelError Fsrs6State
initialFsrsState parameters rating = do
    stability <- weight parameters (ratingGrade rating - 1) >>= checkedStability "initial stability"
    difficulty <- initialDifficulty parameters rating
    mkFsrs6State (stabilityValue stability) (difficultyValue difficulty)

nextFsrsState :: FsrsParameters -> Word32 -> Rating -> Fsrs6State -> Either ModelError Fsrs6State
nextFsrsState parameters elapsedDays rating state = do
    stability <-
        if elapsedDays == 0
            then shortTermStability parameters rating (fsrsStability state)
            else longTermStability parameters elapsedDays rating state
    difficulty <- nextDifficulty parameters rating (fsrsDifficulty state)
    mkFsrs6State (stabilityValue stability) (difficultyValue difficulty)

retrievability :: FsrsParameters -> Word32 -> Stability -> Either ModelError Retrievability
retrievability parameters elapsedDays stability = do
    decayParameter <- weight parameters 20
    let decay = negate decayParameter
        factor = 0.9 ** (1 / decay) - 1
        value = (1 + factor * fromIntegral elapsedDays / stabilityValue stability) ** decay
    checkedRetrievability "retrievability" value

reviewIntervalDays :: FsrsParameters -> DesiredRetention -> Word32 -> Stability -> Either ModelError Word32
reviewIntervalDays parameters desiredRetention maximumInterval stability
    | maximumInterval == 0 = Left MaximumIntervalZero
    | otherwise = do
        decayParameter <- weight parameters 20
        let decay = negate decayParameter
            factor = 0.9 ** (1 / decay) - 1
            rawInterval =
                (stabilityValue stability / factor)
                    * (desiredRetentionValue desiredRetention ** (1 / decay) - 1)
        if not (isFinite rawInterval)
            then Left (NonFiniteComputation "review interval")
            else
                let rounded = round rawInterval :: Integer
                    bounded = min (toInteger maximumInterval) (max 1 rounded)
                 in Right (fromInteger bounded)

initialDifficulty :: FsrsParameters -> Rating -> Either ModelError Difficulty
initialDifficulty parameters rating = do
    w4 <- weight parameters 4
    w5 <- weight parameters 5
    let raw = w4 - exp (w5 * fromIntegral (ratingGrade rating - 1)) + 1
    checkedDifficulty "initial difficulty" (clamp 1 10 raw)

nextDifficulty :: FsrsParameters -> Rating -> Difficulty -> Either ModelError Difficulty
nextDifficulty parameters rating difficulty = do
    w6 <- weight parameters 6
    w7 <- weight parameters 7
    initialEasy <- rawInitialDifficulty parameters Easy
    let current = difficultyValue difficulty
        delta = negate w6 * fromIntegral (ratingGrade rating - 3)
        dampedDelta = (10 - current) * delta / 9
        temporary = current + dampedDelta
        value = clamp 1 10 (w7 * initialEasy + (1 - w7) * temporary)
    checkedDifficulty "next difficulty" value

rawInitialDifficulty :: FsrsParameters -> Rating -> Either ModelError Double
rawInitialDifficulty parameters rating = do
    w4 <- weight parameters 4
    w5 <- weight parameters 5
    checkedFinite
        "raw initial difficulty"
        (w4 - exp (w5 * fromIntegral (ratingGrade rating - 1)) + 1)

shortTermStability :: FsrsParameters -> Rating -> Stability -> Either ModelError Stability
shortTermStability parameters rating stability = do
    w17 <- weight parameters 17
    w18 <- weight parameters 18
    w19 <- weight parameters 19
    let oldStability = stabilityValue stability
        rawIncrease =
            exp (w17 * (fromIntegral (ratingGrade rating - 3) + w18))
                * oldStability ** negate w19
        increase =
            case rating of
                Again -> rawIncrease
                Hard -> max 1 rawIncrease
                Good -> max 1 rawIncrease
                Easy -> max 1 rawIncrease
    checkedStability "short-term stability" (oldStability * increase)

longTermStability :: FsrsParameters -> Word32 -> Rating -> Fsrs6State -> Either ModelError Stability
longTermStability parameters elapsedDays rating state = do
    rememberedProbability <- retrievability parameters elapsedDays (fsrsStability state)
    case rating of
        Again -> nextForgetStability parameters rememberedProbability state
        Hard -> nextRecallStability parameters rememberedProbability rating state
        Good -> nextRecallStability parameters rememberedProbability rating state
        Easy -> nextRecallStability parameters rememberedProbability rating state

nextRecallStability :: FsrsParameters -> Retrievability -> Rating -> Fsrs6State -> Either ModelError Stability
nextRecallStability parameters rememberedProbability rating state = do
    w8 <- weight parameters 8
    w9 <- weight parameters 9
    w10 <- weight parameters 10
    w15 <- weight parameters 15
    w16 <- weight parameters 16
    let difficulty = difficultyValue (fsrsDifficulty state)
        stability = stabilityValue (fsrsStability state)
        recalled = retrievabilityValue rememberedProbability
        hardPenalty = if rating == Hard then w15 else 1
        easyBonus = if rating == Easy then w16 else 1
        increase =
            exp w8
                * (11 - difficulty)
                * stability ** negate w9
                * (exp (w10 * (1 - recalled)) - 1)
                * hardPenalty
                * easyBonus
    checkedStability "next recall stability" (stability * (1 + increase))

nextForgetStability :: FsrsParameters -> Retrievability -> Fsrs6State -> Either ModelError Stability
nextForgetStability parameters rememberedProbability state = do
    w11 <- weight parameters 11
    w12 <- weight parameters 12
    w13 <- weight parameters 13
    w14 <- weight parameters 14
    w17 <- weight parameters 17
    w18 <- weight parameters 18
    let difficulty = difficultyValue (fsrsDifficulty state)
        stability = stabilityValue (fsrsStability state)
        recalled = retrievabilityValue rememberedProbability
        longTerm =
            w11
                * difficulty ** negate w12
                * ((stability + 1) ** w13 - 1)
                * exp (w14 * (1 - recalled))
        shortTermCap = stability / exp (w17 * w18)
    checkedStability "next forget stability" (min longTerm shortTermCap)

checkedStability :: Text -> Double -> Either ModelError Stability
checkedStability label value = do
    finite <- checkedFinite label value
    mkStability (max 0.001 finite)

checkedDifficulty :: Text -> Double -> Either ModelError Difficulty
checkedDifficulty label value = do
    finite <- checkedFinite label value
    mkDifficulty finite

checkedRetrievability :: Text -> Double -> Either ModelError Retrievability
checkedRetrievability label value = do
    finite <- checkedFinite label value
    mkRetrievability finite

checkedFinite :: Text -> Double -> Either ModelError Double
checkedFinite label value
    | isFinite value = Right value
    | otherwise = Left (NonFiniteComputation label)

weight :: FsrsParameters -> Int -> Either ModelError Double
weight parameters index =
    maybe (Left (MissingParameter index)) Right (fsrsParameterAt parameters index)

clamp :: Double -> Double -> Double -> Double
clamp lower upper =
    min upper . max lower

isFinite :: Double -> Bool
isFinite value =
    not (isNaN value || isInfinite value)
