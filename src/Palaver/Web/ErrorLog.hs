module Palaver.Web.ErrorLog (
    logErrorReference,
    ErrorLogSink,
    setErrorLogSink,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.ByteString.Lazy as LazyByteString
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TIO
import Data.Unique (hashUnique, newUnique)
import Palaver.Exception (trySynchronous)
import System.IO (stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | Receives each rendered @palaver_error@ JSON line.
type ErrorLogSink = Text -> IO ()

-- Request handlers, the learning service and the speech client log without a
-- handle of their own, so the process has one sink. It writes to standard
-- error unless replaced, for example by a test that records the lines.
errorLogSink :: IORef ErrorLogSink
errorLogSink = unsafePerformIO (newIORef (TIO.hPutStrLn stderr))
{-# NOINLINE errorLogSink #-}

setErrorLogSink :: ErrorLogSink -> IO ()
setErrorLogSink = atomicWriteIORef errorLogSink

logErrorReference :: Text -> [(Text, Text)] -> IO Text
logErrorReference label fields = do
    unique <- newUnique
    let reference = "error-" <> Text.pack (show (hashUnique unique))
    sink <- readIORef errorLogSink
    _ <- trySynchronous (sink (renderErrorLogLine reference label fields))
    pure reference

renderErrorLogLine :: Text -> Text -> [(Text, Text)] -> Text
renderErrorLogLine reference label fields =
    Text.decodeUtf8 (LazyByteString.toStrict (Aeson.encode logJson))
  where
    logJson =
        Aeson.object
            ( [ "event" Aeson..= ("palaver_error" :: Text)
              , "reference" Aeson..= reference
              , "label" Aeson..= label
              ]
                <> [AesonKey.fromText key Aeson..= value | (key, value) <- fields]
            )
