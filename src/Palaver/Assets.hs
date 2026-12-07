module Palaver.Assets (PublicAsset (..), publicAssets, behaviorAssets) where

import Data.Text (Text)
import Data.Text qualified as T

-- Packaged files served under /static. Those that affect exercise behavior
-- also enter the activity revision.
data PublicAsset = PublicAsset
    { assetName :: Text, packagedFile :: FilePath, mediaType :: Text, affectsExercise :: Bool }
    deriving stock (Eq, Show)

-- Behavior assets retain their deployed digest order.
publicAssets :: [PublicAsset]
publicAssets =
    [ script "htmx.min.js", script "palaver.js", script "hanzi-writer.js", script "palaver-script.js"
    , local "hanzi-phrasebook.json" "application/json; charset=utf-8" True
    , local "palaver.css" "text/css; charset=utf-8" False
    , PublicAsset "arrow-right.svg" "assets/arrow-right.svg" "image/svg+xml" False
    , font "DynaPuff" "DynaPuff-variable.ttf", font "Nunito" "Nunito-Variable.ttf", font "Nunito" "Nunito-Italic-Variable.ttf" ]
  where
    local name = PublicAsset name ("static/" <> T.unpack name)
    script name = local name "application/javascript; charset=utf-8" True
    font family name = PublicAsset name ("assets/" <> family <> "/" <> T.unpack name) "font/ttf" False

behaviorAssets :: [PublicAsset]
behaviorAssets = filter affectsExercise publicAssets
