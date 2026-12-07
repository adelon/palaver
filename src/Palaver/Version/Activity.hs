module Palaver.Version.Activity (ActivityRevision, activityRevision) where

import Data.String (IsString)
import Database.SQLite.Simple.ToField (ToField)
import Control.Exception (evaluate)
import System.IO (IOMode (ReadMode), withBinaryFile)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (encode)
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Palaver.GF.Resources (Registry, artifactFingerprints)
import Palaver.Assets (assetName, packagedFile, behaviorAssets)
import Paths_palaver (getDataFileName)
import System.Environment (getExecutablePath)

newtype ActivityRevision = ActivityRevision Text
    deriving stock (Eq, Show)
    deriving newtype (IsString, ToField)

-- The deployed executable includes the Haskell course catalogue and evaluator.
-- Use logical asset names in the digest so moving an installation is harmless.
activityRevision :: Registry -> IO ActivityRevision
activityRevision registry = do
    executable <- getExecutablePath >>= hashFile
    assets <- traverse (\asset -> (assetName asset,) <$> (getDataFileName (packagedFile asset) >>= hashFile)) behaviorAssets
    pure (ActivityRevision (digest (encode (executable,artifactFingerprints registry,assets))))
  where
    hashFile path = withBinaryFile path ReadMode $ \handle -> BL.hGetContents handle >>= evaluate . digest
    digest = T.decodeUtf8 . BL.toStrict . toLazyByteString . byteStringHex . SHA256.hashlazy
