module Palaver.Web.Static (StaticAsset (..), lookupStaticAsset) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Network.HTTP.Types.Header (Header)
import Palaver.Assets (PublicAsset (..), publicAssets)
import Paths_palaver (getDataFileName)

data StaticAsset = StaticAsset
    { staticAssetPath :: FilePath
    , staticAssetHeaders :: [Header]
    }
    deriving stock (Eq, Show)

lookupStaticAsset :: Text -> IO (Maybe StaticAsset)
lookupStaticAsset name = traverse resolve (find ((== name) . assetName) publicAssets)
  where
    resolve asset = do
        path <- getDataFileName (packagedFile asset)
        pure (StaticAsset path (staticHeaders (mediaType asset)))

staticHeaders :: Text -> [Header]
staticHeaders contentType =
    [ ("Content-Type", Text.encodeUtf8 contentType)
    , ("Cache-Control", "no-store")
    ]
