module Palaver.Exercise.Production (
    ProductionOrthography (..), orthographyText,
    ProductionCheck (..), ProductionFeedback (..), ProductionRetryReason (..),
    ProductionComparison (..), ProductionOutcome (..), ProductionSubmission (..),
    productionOutcomeText, retryReasonText,
    ProductionState (..), emptyProductionState, revealProduction, productionStateValue, readProductionState, validateProductionState,
    assessProduction, productionSucceeded, prepareProductionInput, compareProduction,
) where

import Palaver.Exercise.Answer (answerFits)
import Palaver.Learning.Problem (Problem (..))
import Control.Monad (unless)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Array (array, listArray, (!))
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Input (prepareInput)
import Palaver.GF.Types
import Palaver.Types.Code (decodeCode)

data ProductionOrthography = StrictOrthography | AllowSwedishMarkOmission deriving stock (Eq, Show)
data ProductionCheck = NotChecked | ProductionRecognized GFRecognition | ProductionUnavailable deriving stock (Eq, Show)
data ProductionRetryReason = DifferentAnswer | UnfinishedAnswer | UnrecognizedAnswer deriving stock (Eq, Show, Enum, Bounded)
data ProductionComparison = WholeModel | ReplaceToken Text Text | InsertToken Text | OmitToken Text deriving stock (Eq, Show)
data ProductionFeedback = ProductionCorrect | ProductionWithMarks | ProductionRetry ProductionRetryReason ProductionComparison
    | ProductionEmpty | ProductionLimited | ProductionCheckFailed deriving stock (Eq, Show)
data ProductionOutcome = ProductionAccepted | ProductionAcceptedWithMarks | ProductionRetryRequired deriving stock (Eq, Show, Enum, Bounded)
data ProductionSubmission = ProductionSubmission {productionAnswer :: Text, productionOutcome :: ProductionOutcome} deriving stock (Eq, Show)
data ProductionState = ProductionState
    { productionRevealed :: Bool
    , productionDraft :: Text
    , productionHistory :: [ProductionSubmission]
    , productionFeedback :: Maybe ProductionFeedback
    } deriving stock (Eq, Show)

emptyProductionState :: ProductionState
emptyProductionState = ProductionState False "" [] Nothing

revealProduction :: ProductionState -> ProductionState
revealProduction state = state{productionRevealed=True, productionFeedback=Nothing}

orthographyText :: ProductionOrthography -> Text
orthographyText StrictOrthography = "strict"
orthographyText AllowSwedishMarkOmission = "swedish-mark-omission"
-- The first letter takes the model's case, so sentence capitalization doesn't
-- matter; capitals elsewhere (German nouns) are still checked.
prepareProductionInput :: [Text] -> Text -> Text
prepareProductionInput models raw = case models of
    model:_ -> let normalized = normalize raw
                   firstCase = if T.take 1 model == T.toLower (T.take 1 model) then T.toLower else T.toUpper
               in firstCase (T.take 1 normalized) <> T.drop 1 normalized
    [] -> normalize raw
  where normalize = T.unwords . T.words . T.dropWhileEnd (`elem` (".!?。！？" :: String)) . T.strip . prepareInput

assessProduction :: ProductionOrthography -> [Text] -> ProductionCheck -> Text -> ProductionState -> Either Problem ProductionState
assessProduction policy models check raw state = do
    unless (answerFits raw) (Left AnswerTooLong)
    model <- case models of x:_ -> Right x; [] -> Left (BrokenInvariant "Production has no model answer")
    let prepared = prepareProductionInput models raw
        retry reason = ProductionRetry reason (compareProduction prepared (prepareProductionInput models model))
        feedback = if T.null (T.strip raw) then ProductionEmpty else case check of
            ProductionRecognized ExpectedTreeFound -> ProductionCorrect
            ProductionRecognized OtherInterpretations -> retry DifferentAnswer
            ProductionRecognized (RecognitionLimited _) -> ProductionLimited
            ProductionRecognized (InputRejected rejection)
                | policy == AllowSwedishMarkOmission && any (matchesDroppedMarks prepared . prepareProductionInput models) models -> ProductionWithMarks
                | otherwise -> retry (case rejection of IncompleteInput -> UnfinishedAnswer; FailedToParse -> UnrecognizedAnswer)
            ProductionUnavailable -> ProductionCheckFailed
            NotChecked -> ProductionCheckFailed
        previous = productionHistory state
        history = case gradedOutcome feedback of
            Nothing -> previous
            Just result ->
                let entry = ProductionSubmission raw result
                 in case reverse previous of
                    latest : _ | latest == entry -> previous
                    newestFirst -> reverse (take productionHistoryLimit (entry : newestFirst))
    pure state{productionDraft=raw,productionHistory=history,productionFeedback=Just feedback}

gradedOutcome :: ProductionFeedback -> Maybe ProductionOutcome
gradedOutcome feedback = case feedback of
    ProductionCorrect -> Just ProductionAccepted
    ProductionWithMarks -> Just ProductionAcceptedWithMarks
    ProductionRetry{} -> Just ProductionRetryRequired
    _ -> Nothing

productionHistoryLimit :: Int
productionHistoryLimit = 32

productionSucceeded :: ProductionState -> Bool
productionSucceeded state = productionFeedback state `elem` [Just ProductionCorrect,Just ProductionWithMarks]

matchesDroppedMarks :: Text -> Text -> Bool
matchesDroppedMarks submitted expected = go (T.unpack submitted) (T.unpack expected) False
  where
    go [] [] changed = changed
    go (s:ss) (e:es) changed
        | s == e = go ss es changed
        | Just s == lookup e [('å','a'),('ä','a'),('ö','o'),('Å','A'),('Ä','A'),('Ö','O')] = go ss es True
        | otherwise = False
    go _ _ _ = False

compareProduction :: Text -> Text -> ProductionComparison
compareProduction answer model = case (reverse inputMiddle,reverse modelMiddle) of
    ([input],[expected]) | T.length input <= 64 && T.length expected <= 64 && distance (T.unpack input) (T.unpack expected) <= 2 -> ReplaceToken input expected
    ([],[expected]) -> InsertToken expected
    ([input],[]) -> OmitToken input
    _ -> WholeModel
  where
    (inputRest,modelRest) = dropEqual (T.words answer) (T.words model)
    (inputMiddle,modelMiddle) = dropEqual (reverse inputRest) (reverse modelRest)
    dropEqual (x:xs) (y:ys) | x == y = dropEqual xs ys
    dropEqual xs ys = (xs,ys)

-- Optimal string alignment distance: adjacent transpositions cost 1. The
-- caller limits tokens to 64 characters, so the table stays small.
distance :: String -> String -> Int
distance xs ys = costs ! (m,n)
  where
    m = length xs; n = length ys
    x = listArray (1,m) xs; y = listArray (1,n) ys
    costs = array ((0,0),(m,n)) [((i,j),cost i j) | i <- [0..m],j <- [0..n]]
    cost 0 j = j
    cost i 0 = i
    cost i j = minimum
        ([costs ! (i-1,j) + 1,costs ! (i,j-1) + 1,costs ! (i-1,j-1) + if x ! i == y ! j then 0 else 1]
        <> [costs ! (i-2,j-2) + 1 | i > 1,j > 1,x ! i == y ! (j-1),x ! (i-1) == y ! j])

productionOutcomeText :: ProductionOutcome -> Text
productionOutcomeText ProductionAccepted = "accepted"
productionOutcomeText ProductionAcceptedWithMarks = "accepted-with-marks"
productionOutcomeText ProductionRetryRequired = "retry"

retryReasonText :: ProductionRetryReason -> Text
retryReasonText DifferentAnswer = "different"
retryReasonText UnfinishedAnswer = "unfinished"
retryReasonText UnrecognizedAnswer = "unrecognized"

-- Saved feedback and comparisons are tagged by kind. A kind names its
-- constructor, and its payload fields follow the tag.
data FeedbackKind = CorrectKind | WithMarksKind | RetryKind | EmptyKind | LimitedKind | UnavailableKind
    deriving stock (Eq, Show, Enum, Bounded)

feedbackKind :: ProductionFeedback -> FeedbackKind
feedbackKind feedback = case feedback of
    ProductionCorrect -> CorrectKind
    ProductionWithMarks -> WithMarksKind
    ProductionRetry{} -> RetryKind
    ProductionEmpty -> EmptyKind
    ProductionLimited -> LimitedKind
    ProductionCheckFailed -> UnavailableKind

feedbackKindText :: FeedbackKind -> Text
feedbackKindText CorrectKind = "correct"
feedbackKindText WithMarksKind = "with-marks"
feedbackKindText RetryKind = "retry"
feedbackKindText EmptyKind = "empty"
feedbackKindText LimitedKind = "limited"
feedbackKindText UnavailableKind = "unavailable"

data ComparisonKind = ModelKind | ReplaceKind | InsertKind | OmitKind
    deriving stock (Eq, Show, Enum, Bounded)

comparisonKind :: ProductionComparison -> ComparisonKind
comparisonKind comparison = case comparison of
    WholeModel -> ModelKind
    ReplaceToken{} -> ReplaceKind
    InsertToken{} -> InsertKind
    OmitToken{} -> OmitKind

comparisonKindText :: ComparisonKind -> Text
comparisonKindText ModelKind = "model"
comparisonKindText ReplaceKind = "replace"
comparisonKindText InsertKind = "insert"
comparisonKindText OmitKind = "omit"

productionStateValue :: ProductionState -> Value
productionStateValue state = object
    ["revealed" .= productionRevealed state,"draft" .= productionDraft state
    ,"history" .= [object ["answer" .= productionAnswer entry,"outcome" .= productionOutcomeText (productionOutcome entry)] | entry <- productionHistory state]
    ,"feedback" .= fmap feedbackValue (productionFeedback state)]
  where
    feedbackValue feedback = object $ ("kind" .= feedbackKindText (feedbackKind feedback)) : case feedback of
        ProductionRetry reason comparison -> ["reason" .= retryReasonText reason,"comparison" .= comparisonValue comparison]
        _ -> []
    comparisonValue comparison = object $ ("kind" .= comparisonKindText (comparisonKind comparison)) : case comparison of
        WholeModel -> []
        ReplaceToken input expected -> ["input" .= input,"expected" .= expected]
        InsertToken expected -> ["expected" .= expected]
        OmitToken input -> ["input" .= input]

validateProductionState :: ProductionState -> Either Text ()
validateProductionState state = do
    unless (answerFits draft && length history <= productionHistoryLimit) (Left "Invalid production history")
    unless (all validAnswer history) (Left "Invalid production history answer")
    unless (not (productionRevealed state) || feedback == Nothing) (Left "Revealed production has pending feedback")
    unless reachable (Left "Production history disagrees with the draft and feedback")
  where
    draft = productionDraft state
    feedback = productionFeedback state
    history = productionHistory state
    validAnswer entry = answerFits (productionAnswer entry) && not (T.null (T.strip (productionAnswer entry)))
    retry entry = productionOutcome entry == ProductionRetryRequired
    reachable = case feedback >>= gradedOutcome of
        Just outcome -> case reverse history of
            latest:earlier -> latest == ProductionSubmission draft outcome && all retry earlier
            [] -> False
        Nothing -> all retry history && case feedback of
            Nothing -> productionRevealed state || (T.null draft && null history)
            Just ProductionEmpty -> T.null (T.strip draft)
            Just _ -> not (T.null (T.strip draft))

readProductionState :: Value -> Either Text ProductionState
readProductionState value = do
    state <- first T.pack (parseEither parseState value)
    state <$ validateProductionState state
  where
    parseState = withObject "ProductionState" $ \o -> ProductionState
        <$> o .: "revealed"
        <*> o .: "draft"
        <*> (o .: "history" >>= traverse parseEntry)
        <*> (o .: "feedback" >>= traverse parseFeedback)
    parseEntry = withObject "ProductionSubmission" $ \entry -> ProductionSubmission
        <$> entry .: "answer"
        <*> (entry .: "outcome" >>= decodeCode "production outcome" productionOutcomeText)
    parseFeedback = withObject "ProductionFeedback" $ \o -> do
        kind <- o .: "kind" >>= decodeCode "production feedback" feedbackKindText
        case kind of
            CorrectKind -> pure ProductionCorrect
            WithMarksKind -> pure ProductionWithMarks
            RetryKind -> ProductionRetry
                <$> (o .: "reason" >>= decodeCode "production retry reason" retryReasonText)
                <*> (o .: "comparison" >>= parseComparison)
            EmptyKind -> pure ProductionEmpty
            LimitedKind -> pure ProductionLimited
            UnavailableKind -> pure ProductionCheckFailed
    parseComparison = withObject "ProductionComparison" $ \o -> do
        kind <- o .: "kind" >>= decodeCode "production comparison" comparisonKindText
        case kind of
            ModelKind -> pure WholeModel
            ReplaceKind -> ReplaceToken <$> o .: "input" <*> o .: "expected"
            InsertKind -> InsertToken <$> o .: "expected"
            OmitKind -> OmitToken <$> o .: "input"
