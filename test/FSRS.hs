module FSRS (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)
import Control.Monad (foldM)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (traverse_)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 qualified as ISO8601
import FSRS.Json
import FSRS.Model
import FSRS.Scheduler
import FSRS.Types

tests :: TestTree
tests = testGroup "FSRS"
    [ testCase "parameters" runParameterCoverage
    , testCase "py-fsrs v6.3.2 vectors" (loadFixtures >>= traverse_ runFixtureCase)
    , testCase "phase transitions" runPhaseCoverage
    , testCase "intervals" runIntervalCoverage
    , testCase "replay" runReplayCoverage
    , testCase "JSON boundaries" runJsonCoverage
    ]

runParameterCoverage :: IO ()
runParameterCoverage = do
    assertEqual "rating grades" [1, 2, 3, 4] (map ratingGrade (NonEmpty.toList allRatings))
    assertEqual "rating grade decode" (map Just (NonEmpty.toList allRatings)) (map ratingFromGrade [1 .. 4])
    assertEqual "rating rejects grade zero" Nothing (ratingFromGrade 0)
    assertEqual "rating rejects grade five" Nothing (ratingFromGrade 5)
    assertLeft "parameter count" (mkFsrsParameters (take 20 (fsrsParameterValues defaultFsrsParameters)))
    assertLeft "parameter lower bound" (mkFsrsParameters (replaceAt 0 0 (fsrsParameterValues defaultFsrsParameters)))
    assertLeft "parameter upper bound" (mkFsrsParameters (replaceAt 20 0.9 (fsrsParameterValues defaultFsrsParameters)))
    assertLeft "parameter NaN" (mkFsrsParameters (replaceAt 0 (0 / 0) (fsrsParameterValues defaultFsrsParameters)))
    assertLeft "parameter infinity" (mkFsrsParameters (replaceAt 0 (1 / 0) (fsrsParameterValues defaultFsrsParameters)))
    assertLeft "invalid stability" (mkStability 0)
    assertLeft "non-finite stability" (mkStability (1 / 0))
    assertLeft "invalid difficulty" (mkDifficulty 11)
    assertLeft "invalid retrievability" (mkRetrievability (-0.1))
    assertLeft "invalid desired retention" (mkDesiredRetention 1)
    initialEasy <- assertRight "initial Easy state" (initialFsrsState defaultFsrsParameters Easy)
    assertEqual "initial Easy difficulty is clamped" 1 (difficultyValue (fsrsDifficulty initialEasy))

runPhaseCoverage :: IO ()
runPhaseCoverage = do
    let start = timestamp "2026-01-01T00:00:00Z"
        config = palaverSchedulerConfigV1
        fresh = newCard start
    initialAgain <- applied "initial Again" config start Again fresh
    initialGood <- applied "initial Good" config start Good fresh
    reviewAgain <- applied "review Again" config (addUTCTime (10 * nominalDay) start) Again initialGood

    assertPreviewPhases "new" config start fresh [Learning, Learning, Review, Review]
    assertPreviewPhases "learning" config (addUTCTime 600 start) initialAgain [Learning, Learning, Review, Review]
    assertPreviewPhases "review" config (addUTCTime nominalDay start) initialGood [Relearning, Review, Review, Review]
    assertPreviewPhases "relearning" config (addUTCTime 600 (addUTCTime (10 * nominalDay) start)) reviewAgain [Relearning, Relearning, Review, Review]

    learningReviewed <- expectedReviewed "learning reviewed card" initialAgain
    assertEqual "first review count" 1 (reviewedReviewCount learningReviewed)
    assertEqual "first lapse count" 0 (reviewedLapseCount learningReviewed)
    lapsedReviewed <- expectedReviewed "lapsed reviewed card" reviewAgain
    assertEqual "lapse review count" 2 (reviewedReviewCount lapsedReviewed)
    assertEqual "Review Again increments lapse" 1 (reviewedLapseCount lapsedReviewed)

    assertLeft "review before card creation" (reviewCard config (addUTCTime (-1) start) Good fresh)
    assertLeft "review before previous review" (reviewCard config (addUTCTime (-1) start) Good initialGood)

    traverse_ checkRoundTrip [initialAgain, initialGood, reviewAgain]
  where
    checkRoundTrip schedule = do
        encoded <- assertRight "encode persisted phase" (cardScheduleToJson schedule)
        assertEqual "schedule round trip" (Right schedule) (cardScheduleFromJson encoded)

runIntervalCoverage :: IO ()
runIntervalCoverage = do
    retention <- assertRight "desired retention" (mkDesiredRetention 0.9)
    stabilityTwoAndHalf <- assertRight "2.5 stability" (mkStability 2.5)
    stabilityThreeAndHalf <- assertRight "3.5 stability" (mkStability 3.5)
    assertEqual
        "half-to-even rounds 2.5 down to even"
        (Right 2)
        (reviewIntervalDays defaultFsrsParameters retention 36500 stabilityTwoAndHalf)
    assertEqual
        "half-to-even rounds 3.5 up to even"
        (Right 4)
        (reviewIntervalDays defaultFsrsParameters retention 36500 stabilityThreeAndHalf)
    huge <- assertRight "huge stability" (mkStability 1000000)
    assertEqual
        "maximum interval cap"
        (Right 36500)
        (reviewIntervalDays defaultFsrsParameters retention 36500 huge)
    lowerRetention <- assertRight "lower desired retention" (mkDesiredRetention 0.8)
    stabilityTen <- assertRight "10-day stability" (mkStability 10)
    assertEqual
        "desired retention interval inversion"
        (Right 33)
        (reviewIntervalDays defaultFsrsParameters lowerRetention 36500 stabilityTen)
    assertLeft
        "maximum interval must be positive"
        (reviewIntervalDays defaultFsrsParameters retention 0 stabilityTwoAndHalf)

runReplayCoverage :: IO ()
runReplayCoverage = do
    let start = timestamp "2026-01-01T00:00:00Z"
        inputs =
            [ ReplayReview 10 start Again
            , ReplayReview 11 start Good
            , ReplayReview 12 (addUTCTime nominalDay start) Easy
            ]
    replayed <- assertRight "replay" (replayReviews palaverSchedulerConfigV1 inputs)
    folded <- assertRight "manual replay fold" (foldM applyReplay (newCard start) inputs)
    assertEqual "replay equals direct transitions" (Just folded) replayed
    _ <- assertRight "equal timestamps are accepted" (replayReviews palaverSchedulerConfigV1 (take 2 inputs))
    assertLeft
        "event sequence must increase"
        (replayReviews palaverSchedulerConfigV1 [ReplayReview 2 start Good, ReplayReview 2 start Easy])

    state <- assertRight "overflow state" (mkFsrs6State 2 5)
    reviewed <- assertRight "overflow reviewed card" (mkReviewedCard state start maxBound 0)
    scheduled <- assertRight "overflow schedule" (mkReviewCard reviewed start)
    assertLeft "review count cannot overflow" (reviewCard palaverSchedulerConfigV1 start Good scheduled)
  where
    applyReplay schedule input =
        scheduledReviewAfter
            <$> reviewCard palaverSchedulerConfigV1 (replayReviewedAt input) (replayRating input) schedule

runJsonCoverage :: IO ()
runJsonCoverage = do
    let start = timestamp "2026-01-01T00:00:00Z"
    schedule <- applied "JSON source schedule" palaverSchedulerConfigV1 start Good (newCard start)
    encoded <- assertRight "encode schedule" (cardScheduleToJson schedule)
    assertBool "schedule timestamp uses six digits and Z" ("\"2026-01-01T00:00:00.000000Z\"" `Text.isInfixOf` encoded)
    assertLeft "new card is not persisted" (cardScheduleToJson (newCard start))

    _ <- assertRight "valid seven-field learning schedule" (cardScheduleFromJson learningJson)
    let reject label old new = assertJsonLeft label (Text.replace old new learningJson)
    reject "unknown schedule phase" "learning" "graduated"
    reject "learning phase rejects step" "}" ",\"step\":0}"
    reject "unknown schedule field" "}" ",\"schemaVersion\":1}"
    reject "zero review count" "\"reviewCount\":1" "\"reviewCount\":0"
    reject "lapse exceeds reviews" "\"lapseCount\":0" "\"lapseCount\":2"
    reject "invalid stability" "\"stability\":2" "\"stability\":0"
    reject "invalid difficulty" "\"difficulty\":5" "\"difficulty\":11"
    reject "noncanonical timestamp" "02T00:00:00.000000Z" "02T00:00:00Z"
    reject "due before last review" "2026-01-02" "2025-12-31"
    assertLeft "oversized schedule" (cardScheduleFromJson (Text.replicate (scheduleJsonLimitBytes + 1) "x"))

    let submicro = timestamp "2026-01-01T00:00:00.0000001Z"
    submicroSchedule <- applied "submicro schedule" palaverSchedulerConfigV1 submicro Good (newCard submicro)
    assertLeft "encoder rejects noncanonical submicrosecond time" (cardScheduleToJson submicroSchedule)

runFixtureCase :: FixtureCase -> IO ()
runFixtureCase fixture =
    case fixtureSteps fixture of
        [] -> failTest ("empty fixture: " <> fixtureName fixture)
        firstStep : _ -> do
            _ <- foldM (runFixtureStep (fixtureName fixture)) (newCard (fixtureReviewedAt firstStep), 0 :: Int) (fixtureSteps fixture)
            pure ()

runFixtureStep :: Text -> (CardSchedule, Int) -> FixtureStep -> IO (CardSchedule, Int)
runFixtureStep caseName (before, index) fixtureStep = do
    result <- assertRight (caseName <> " step " <> Text.pack (show index)) (reviewCard palaverSchedulerConfigV1 (fixtureReviewedAt fixtureStep) (fixtureRating fixtureStep) before)
    let after = scheduledReviewAfter result
        expected = fixtureExpected fixtureStep
        label suffix = caseName <> " step " <> Text.pack (show index) <> " " <> suffix
    assertEqual (label "phase") (expectedPhase expected) (schedulePhase after)
    assertEqual (label "due") (expectedDueAt expected) (scheduleDueAt after)
    reviewed <- expectedReviewed (label "reviewed card") after
    assertEqual (label "last review") (expectedLastReviewAt expected) (reviewedLastReviewAt reviewed)
    assertApprox (label "stability") (expectedStability expected) (stabilityValue (fsrsStability (reviewedFsrsState reviewed)))
    assertApprox (label "difficulty") (expectedDifficulty expected) (difficultyValue (fsrsDifficulty (reviewedFsrsState reviewed)))
    pure (after, index + 1)

assertPreviewPhases :: Text -> SchedulerConfig -> UTCTime -> CardSchedule -> [ReviewPhase] -> IO ()
assertPreviewPhases label config reviewedAt schedule expectedPhases = do
    preview <- assertRight (label <> " preview") (previewReview config reviewedAt schedule)
    let outcomes = [againOutcome preview, hardOutcome preview, goodOutcome preview, easyOutcome preview]
    assertEqual (label <> " preview phases") expectedPhases (map (schedulePhase . scheduledReviewAfter) outcomes)
    individual <- traverse (\rating -> assertRight (label <> " individual") (reviewCard config reviewedAt rating schedule)) (NonEmpty.toList allRatings)
    assertEqual (label <> " preview matches individual reviews") individual outcomes

applied :: Text -> SchedulerConfig -> UTCTime -> Rating -> CardSchedule -> IO CardSchedule
applied label config reviewedAt rating schedule =
    scheduledReviewAfter <$> assertRight label (reviewCard config reviewedAt rating schedule)

expectedReviewed :: Text -> CardSchedule -> IO ReviewedCard
expectedReviewed label schedule =
    case scheduleReviewedCard schedule of
        Just reviewed -> pure reviewed
        Nothing -> failTest (label <> " unexpectedly has no reviewed state")

loadFixtures :: IO [FixtureCase]
loadFixtures = do
    source <- TIO.readFile "test/fixtures/fsrs/v6.3.2.jsonl"
    decoded <- traverse decodeFixtureLine (zip [1 :: Int ..] (Text.lines source))
    case decoded of
        FixtureMetadata oracle version sourceCommit configuration : rest -> do
            assertEqual "fixture oracle" "py-fsrs" oracle
            assertEqual "fixture version" "6.3.2" version
            assertEqual
                "fixture source commit"
                "9446cb06605c597a063aeee49f7d188d42e34dc2"
                sourceCommit
            assertEqual
                "fixture scheduler configuration"
                (FixtureConfiguration 0.9 [600] [600] 36500 False)
                configuration
            traverse expectCase rest
        _ -> failTest "FSRS fixture metadata must be the first JSONL record"
  where
    decodeFixtureLine (lineNumber, line) =
        case Aeson.eitherDecodeStrict' (Text.encodeUtf8 line) of
            Left err -> failTest ("fixture line " <> Text.pack (show lineNumber) <> " failed to decode: " <> Text.pack err)
            Right value -> pure value
    expectCase fixtureLine =
        case fixtureLine of
            FixtureCaseLine fixture -> pure fixture
            FixtureMetadata {} -> failTest "FSRS fixture contains repeated metadata"

data FixtureLine
    = FixtureMetadata !Text !Text !Text !FixtureConfiguration
    | FixtureCaseLine !FixtureCase
    deriving stock (Eq, Show)

instance Aeson.FromJSON FixtureLine where
    parseJSON =
        Aeson.withObject "FixtureLine" $ \object -> do
            kind <- object Aeson..: "kind"
            case (kind :: Text) of
                "metadata" ->
                    FixtureMetadata
                        <$> object Aeson..: "oracle"
                        <*> object Aeson..: "version"
                        <*> object Aeson..: "sourceCommit"
                        <*> object Aeson..: "configuration"
                "case" -> FixtureCaseLine <$> Aeson.parseJSON (Aeson.Object object)
                _ -> fail ("unknown fixture line kind: " <> Text.unpack kind)

data FixtureConfiguration = FixtureConfiguration
    { fixtureDesiredRetention :: !Double
    , fixtureLearningStepsSeconds :: ![Int]
    , fixtureRelearningStepsSeconds :: ![Int]
    , fixtureMaximumIntervalDays :: !Int
    , fixtureFuzzing :: !Bool
    }
    deriving stock (Eq, Show)

instance Aeson.FromJSON FixtureConfiguration where
    parseJSON =
        Aeson.withObject "FixtureConfiguration" $ \object ->
            FixtureConfiguration
                <$> object Aeson..: "desiredRetention"
                <*> object Aeson..: "learningStepsSeconds"
                <*> object Aeson..: "relearningStepsSeconds"
                <*> object Aeson..: "maximumIntervalDays"
                <*> object Aeson..: "fuzzing"

data FixtureCase = FixtureCase
    { fixtureName :: !Text
    , fixtureSteps :: ![FixtureStep]
    }
    deriving stock (Eq, Show)

instance Aeson.FromJSON FixtureCase where
    parseJSON =
        Aeson.withObject "FixtureCase" $ \object ->
            FixtureCase <$> object Aeson..: "name" <*> object Aeson..: "steps"

data FixtureStep = FixtureStep
    { fixtureReviewedAt :: !UTCTime
    , fixtureRating :: !Rating
    , fixtureExpected :: !ExpectedSchedule
    }
    deriving stock (Eq, Show)

instance Aeson.FromJSON FixtureStep where
    parseJSON =
        Aeson.withObject "FixtureStep" $ \object ->
            FixtureStep
                <$> (object Aeson..: "reviewedAt" >>= parseFixtureTimestamp)
                <*> (object Aeson..: "rating" >>= parseFixtureRating)
                <*> object Aeson..: "expected"

data ExpectedSchedule = ExpectedSchedule
    { expectedPhase :: !ReviewPhase
    , expectedStability :: !Double
    , expectedDifficulty :: !Double
    , expectedDueAt :: !UTCTime
    , expectedLastReviewAt :: !UTCTime
    }
    deriving stock (Eq, Show)

instance Aeson.FromJSON ExpectedSchedule where
    parseJSON =
        Aeson.withObject "ExpectedSchedule" $ \object ->
            ExpectedSchedule
                <$> (object Aeson..: "phase" >>= parseFixturePhase)
                <*> object Aeson..: "stability"
                <*> object Aeson..: "difficulty"
                <*> (object Aeson..: "dueAt" >>= parseFixtureTimestamp)
                <*> (object Aeson..: "lastReviewAt" >>= parseFixtureTimestamp)

parseFixtureRating :: Text -> Aeson.Parser Rating
parseFixtureRating source =
    case source of
        "again" -> pure Again
        "hard" -> pure Hard
        "good" -> pure Good
        "easy" -> pure Easy
        _ -> fail ("unknown fixture rating: " <> Text.unpack source)

parseFixturePhase :: Text -> Aeson.Parser ReviewPhase
parseFixturePhase source =
    case source of
        "learning" -> pure Learning
        "review" -> pure Review
        "relearning" -> pure Relearning
        _ -> fail ("unknown fixture phase: " <> Text.unpack source)

parseFixtureTimestamp :: Text -> Aeson.Parser UTCTime
parseFixtureTimestamp source =
    maybe (fail ("invalid fixture timestamp: " <> Text.unpack source)) pure (ISO8601.iso8601ParseM (Text.unpack normalized))
  where
    normalized = Text.replace "+00:00" "Z" source

learningJson :: Text
learningJson =
    "{\"phase\":\"learning\",\"stability\":2,\"difficulty\":5,\"reviewCount\":1,\"lapseCount\":0,"
        <> "\"dueAt\":\"2026-01-02T00:00:00.000000Z\",\"lastReviewAt\":\"2026-01-01T00:00:00.000000Z\"}"

assertJsonLeft :: Text -> Text -> IO ()
assertJsonLeft label =
    assertLeft label . cardScheduleFromJson

assertApprox :: Text -> Double -> Double -> IO ()
assertApprox label expected actual
    | abs (expected - actual) <= 1e-12 * max 1 (abs expected) = pure ()
    | otherwise =
        failTest
            ( label
                <> " failed\nexpected: "
                <> Text.pack (show expected)
                <> "\nactual: "
                <> Text.pack (show actual)
            )

assertEqual :: (Eq a, Show a) => Text -> a -> a -> IO ()
assertEqual label expected actual
    | expected == actual = pure ()
    | otherwise =
        failTest
            ( label
                <> " failed\nexpected: "
                <> Text.pack (show expected)
                <> "\nactual: "
                <> Text.pack (show actual)
            )

assertBool :: Text -> Bool -> IO ()
assertBool _ True = pure ()
assertBool label False = failTest (label <> " failed")

assertRight :: (Show e) => Text -> Either e a -> IO a
assertRight _ (Right value) = pure value
assertRight label (Left err) = failTest (label <> " failed with Left: " <> Text.pack (show err))

assertLeft :: (Show a) => Text -> Either e a -> IO ()
assertLeft _ (Left _) = pure ()
assertLeft label (Right value) = failTest (label <> " unexpectedly succeeded: " <> Text.pack (show value))

failTest :: Text -> IO a
failTest = fail . Text.unpack

replaceAt :: Int -> a -> [a] -> [a]
replaceAt index replacement values =
    [if current == index then replacement else value | (current, value) <- zip [0 ..] values]

timestamp :: String -> UTCTime
timestamp source =
    case ISO8601.iso8601ParseM source of
        Just value -> value
        Nothing -> error ("invalid test timestamp: " <> source)

nominalDay :: Num a => a
nominalDay = 24 * 60 * 60
