module FinnishPoliteness (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Palaver.Content.Load (LoadedContent (..))
import TestSupport (right)
import Palaver.Language (Language (..))
import Control.Monad (forM_)
import Data.Set qualified as Set
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday (prepareEveryday)
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.GF.Resources

tests :: IO LoadedContent -> TestTree
tests published = testGroup "Finnish requests"
    [ testCase "polite models, alternatives and punctuation" (published >>= exercise . loadedRegistry)
    ]

exercise :: Registry -> IO ()
exercise raw = do
    let drink = RequestDrink (Serving Cup Tea)
        quantity = RequestQuantity Three Apple
        cases = [(AskToRepeat,"Voisitko toistaa?","toista se kiitos")
                ,(drink,"Saisinko kupin teetä?","kuppi teetä kiitos")]
        tasks = [EverydayTask selected TypedRecall | selected <- quantity : [selected | (selected,_,_) <- cases]]
        uses = [(target,cue,task) | task <- tasks, (target,cue) <- [(Finnish,English),(English,Finnish)]]
    registry <- right =<< resolveRequests raw (Set.unions
        [communicationRequests target [cue] task | (target,cue,task) <- uses])
    forM_ cases $ \(selected,expected,previous) -> do
        material <- right (prepareEveryday registry Finnish English selected TypedRecall)
        assertEqual (show selected) (Uttered (Utterance Finnish expected Nothing))
            (materialModel material)
        forM_ [expected,previous] $ \answer ->
            assertEqual (show (selected,answer)) (Just Achieved) (classifyAnswer material answer)
    english <- right (prepareEveryday registry English Finnish AskToRepeat TypedRecall)
    assertEqual "Question punctuation follows the language of each utterance: prompt"
        (Uttered (Utterance Finnish "Voisitko toistaa?" Nothing)) (materialPrompt english)
    assertEqual "Question punctuation follows the language of each utterance: model"
        (Uttered (Utterance English "repeat that please" Nothing)) (materialModel english)
    forM_ [(drink,"kuppi teetä"),(quantity,"kolme omenaa")] $ \(selected,label) -> do
        material <- right (prepareEveryday registry English Finnish selected TypedRecall)
        assertEqual "Drink and quantity cues remain noun labels" (Uttered (Utterance Finnish label Nothing)) (materialPrompt material)
