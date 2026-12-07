module CopyTest (tests) where

import Control.Applicative ((<|>))
import Control.Monad (forM_)
import Data.Data (Data, cast, dataTypeConstrs, dataTypeOf, fromConstrM)
import Data.Text qualified as T
import Palaver.Copy
import Palaver.Language (Language (French), selectorLanguages)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

tests :: TestTree
tests = testGroup "copy"
    [ frenchSpacing
    , testCase "stroke count placeholders" $ forM_ selectorLanguages $ \language -> do
        let label = uiText language . UiScriptMistakes
            template = label CountPlaceholder
        assertEqual (show language) 1 (T.count "{count}" template)
        assertEqual (show language) (T.replace "{count}" "12" template) (label (Strokes 12))
    ]

-- French high punctuation and guillemets take a narrow no-break space (U+202F),
-- which an ordinary space would let the line break separate.
frenchSpacing :: TestTree
frenchSpacing = testCase "French narrow no-break spaces" $ do
    messages <- samples UiHome
    descriptions <- samples FormFits
    let texts = map (uiText French) messages <> map (descriptionText French) descriptions
        loose = [text | text <- texts, any (`T.isInfixOf` text) [" ?"," !"," ;"," :"," »","« ","\x00a0?","\x00a0:"]]
    assertEqual "French catalogue spacing" [] loose

samples :: Data a => a -> IO [a]
samples witness = traverse (fromConstrM field) (dataTypeConstrs (dataTypeOf witness))
  where
    field :: Data b => IO b
    field = maybe (fail "Missing sample message argument") pure (cast (2 :: Int) <|> cast (Strokes 2))
