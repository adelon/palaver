module Palaver.Exception (
    trySynchronous,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)

trySynchronous :: IO a -> IO (Either SomeException a)
trySynchronous action = do
    result <- try action
    case result of
        Right value -> pure (Right value)
        Left exception ->
            case fromException exception of
                Just asyncException -> throwIO (asyncException :: SomeAsyncException)
                Nothing -> pure (Left exception)
