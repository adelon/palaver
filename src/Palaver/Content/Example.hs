module Palaver.Content.Example (ExampleSpec (..), PreparedExample (..), prepareExample, exampleValue) where

import Palaver.Language (Language (Swedish))
import Control.Monad (unless)
import Control.Monad.Trans.Except
import Data.Aeson (Value, object, (.=))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Palaver.Content.Vocabulary
import Palaver.Exercise.Task
import Palaver.GF.Grammar
import Palaver.GF.Presentation (Presentation (SwedishEnglishGloss))
import Palaver.GF.Resources

data ExampleSpec = ExampleSpec ExpressionSpec Bool deriving stock (Eq, Show)
data PreparedExample = PreparedExample
    { exampleForms :: Map Language Text
    , exampleGloss :: Maybe Text
    } deriving stock (Eq, Show)

exampleValue :: PreparedExample -> Value
exampleValue example = object ["forms" .= exampleForms example,"gloss" .= exampleGloss example]

prepareExample :: Registry -> GrammarId -> Language -> Map Language Profile -> Map VocabId StudyItem
    -> ExampleSpec -> IO (Either Text PreparedExample)
prepareExample registry grammarId target profiles vocabulary (ExampleSpec expression showGloss) = runExceptT $ do
    prepared <- ExceptT (prepareExpression registry grammarId profiles vocabulary expression)
    forms <- except (Map.traverseWithKey (\language _ -> expressionReference language prepared) profiles)
    gloss <- if not showGloss then pure Nothing else do
        unless (target == Swedish && grammarId == LearningGrammar && case expression of Word{} -> False; _ -> True)
            (throwE "English glosses cover Swedish noun phrases and adjective predicates only")
        grammar <- except (registryGrammar registry grammarId)
        presentation <- except (registryProfile registry grammarId SwedishEnglishGloss)
        Just <$> ExceptT (linearizeChecked grammar presentation (expressionTree prepared))
    pure (PreparedExample forms gloss)
