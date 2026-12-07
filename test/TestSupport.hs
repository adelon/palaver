module TestSupport (right, left, submitAttempt, ErrorLog, recordErrorLog, loggedError) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Aeson (decodeStrict)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import GHC.Stack (HasCallStack)
import Palaver.Exercise.Submission (Submission)
import Palaver.Learning.Problem (Problem)
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Types (Attempt)
import Palaver.Types (AttemptId, LearnerId)
import Palaver.Web.ErrorLog (setErrorLogSink)
import Test.Tasty.HUnit (assertFailure)

right :: (HasCallStack, Show e) => Either e a -> IO a
right = either (assertFailure . ("Expected Right, got Left " <>) . show) pure

left :: (HasCallStack, Show a) => Either e a -> IO e
left = either pure (assertFailure . ("Expected Left, got Right " <>) . show)

-- | The suite's error-log lines, newest first.
newtype ErrorLog = ErrorLog (IORef [Text])

-- | Replace the process's error-log sink so its lines reach the suite, not stderr.
recordErrorLog :: IO ErrorLog
recordErrorLog = do
    recorded <- newIORef []
    setErrorLogSink (\line -> atomicModifyIORef' recorded (\previous -> (line : previous, ())))
    pure (ErrorLog recorded)

-- | The fields of the logged line with a reference. References are unique in
-- the process, so concurrent tests find only their own line.
loggedError :: HasCallStack => ErrorLog -> Text -> IO (Map Text Text)
loggedError (ErrorLog recorded) reference = do
    entries <- readIORef recorded
    let decoded = [fields | line <- entries, Just fields <- [decodeStrict (T.encodeUtf8 line)]]
    maybe (assertFailure ("No error-log line for " <> show reference)) pure
        (find ((== Just reference) . Map.lookup "reference") decoded)

-- Submits to an attempt the way the web handler does: read it, then submit.
submitAttempt :: Service.Learning -> LearnerId -> AttemptId -> Submission -> IO (Either Problem Attempt)
submitAttempt learning learner aid submission = runExceptT $ do
    (course,_,attempt) <- ExceptT (Service.getAttempt learning learner aid)
    ExceptT (Service.submitFrom learning learner course attempt submission)
