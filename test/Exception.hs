module Exception (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
import Control.Exception (AsyncException (ThreadKilled), SomeException, throwIO, try)
import Palaver.Exception (trySynchronous)

tests :: TestTree
tests = testGroup "exception handling"
    [ testCase "synchronous failure" $ do
        synchronous <- trySynchronous (throwIO (userError "synchronous failure"))
        assertLeft "trySynchronous returns synchronous failures" (synchronous :: Either SomeException ())
    , testCase "asynchronous cancellation" $ do
        asynchronous <-
            try (trySynchronous (throwIO ThreadKilled))
                :: IO (Either AsyncException (Either SomeException ()))
        case asynchronous of
            Left ThreadKilled -> pure ()
            other -> assertFailure ("trySynchronous rethrows asynchronous exceptions, got " <> show other)
    ]

assertLeft :: Show b => String -> Either a b -> IO ()
assertLeft _ (Left _) = pure ()
assertLeft label (Right value) = assertFailure (label <> ", got Right " <> show value)
