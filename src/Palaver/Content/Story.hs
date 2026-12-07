module Palaver.Content.Story (
    StorySpec (..), StoryBeatSpec (..), StoryContrast (..),
    Story (..), StoryBeat (..), StoryBlank (..), prepareStory, shuffleStory,
    storyValue, storyAnswer,
) where

import Control.Monad (forM, unless)
import Control.Monad.Trans.Except
import Data.Aeson
import Data.Bifunctor (first)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Localized
import Palaver.Exercise.Attempt (AttemptSeed)
import Palaver.Exercise.Shuffle (shuffle, withSeeds)
import Palaver.Language (Language (English, Finnish), languageTag)
import Palaver.GF.Presentation (Presentation (..))
import Palaver.GF.Grammar
import Palaver.GF.Interlinear
import Palaver.GF.Resources
import Palaver.Types.Slug (isSafeSlug)

-- Words in a story aren't added to the learner's vocabulary or reviews.
data StorySpec = StorySpec
    { storyId :: Text, storyTarget :: Language, storyTitles :: Localized
    , storyBeats :: NonEmpty StoryBeatSpec
    } deriving stock (Eq, Show)
data StoryBeatSpec
    = Passage Text
    | Question { questionPassage :: Text, questionAnswer :: Text
               , questionContrast :: StoryContrast, questionDistractors :: NonEmpty Text }
    deriving stock (Eq, Show)
data StoryContrast = LexicalMeaning | GrammaticalMeaning deriving stock (Eq, Show)
data Story = Story {storyTitle :: Text, storyPassages :: NonEmpty StoryBeat} deriving stock (Eq, Show)
data StoryBeat = StoryBeat {beatUtterance :: InterlinearUtterance, beatBlank :: Maybe StoryBlank} deriving stock (Eq, Show)
data StoryBlank = StoryBlank {blankCell :: Int, blankChoices :: [Text]} deriving stock (Eq, Show)

prepareStory :: Registry -> Language -> [Language] -> StorySpec -> IO (Either Text (Map Language Story))
prepareStory registry target cues spec = runExceptT $ do
    ensure (isSafeSlug (storyId spec) && target == storyTarget spec && length (storyBeats spec) <= 100) "Invalid story declaration"
    grammar <- except (registryGrammar registry StoryGrammar)
    targetProfile <- except (registryProfile registry StoryGrammar (Natural target))
    titleFor <- except (compileTranslation RequiredText (storyId spec <> "/title") (storyTitles spec))
    interlinear <- case target of
        English -> pure EnglishInterlinear
        Finnish -> pure FinnishInterlinear
        _ -> throwE ("No interlinear presentation for " <> languageTag target)
    projection <- except (registryProfile registry StoryGrammar interlinear)
    let numbered = NE.zip (1 :| [2 :: Int ..]) (storyBeats spec)
        location index = storyId spec <> "/" <> T.pack (show index)
    prepared <- forM numbered $ \(index, beat) -> do
        trees <- except (first ((location index <> ": ") <>) (prepareBeat grammar beat))
        pure (location index, trees)
    Map.fromList <$> forM cues (\language -> do
        title <- except (titleFor language)
        cueProfile <- except (registryProfile registry StoryGrammar (Natural language))
        let resolve tree = ExceptT (fmap (first unInterlinearError) (resolveInterlinearUtterance grammar targetProfile cueProfile projection tree))
        beats <- forM prepared $ \(owner, (correct, question)) ->
            withExceptT ((owner <> "/" <> languageTag language <> ": ") <>) $ do
                utterance <- resolve correct
                blank <- forM question $ \(contrast, trees) -> do
                    alternatives <- traverse resolve trees
                    except (makeBlank contrast utterance alternatives)
                pure (StoryBeat utterance blank)
        pure (language,Story title beats))
  where
    ensure condition message = except (unless condition (Left message))

prepareBeat :: Grammar -> StoryBeatSpec -> Either Text (CheckedExpr, Maybe (StoryContrast, NonEmpty CheckedExpr))
prepareBeat grammar beat = case beat of
    Passage source -> do
        correct <- checkExpression grammar source >>= utterance
        pure (correct, Nothing)
    Question source answer contrast distractors -> do
        unless (length distractors <= 5) (Left "Too many story distractors")
        fill <- expressionTemplate grammar source
        let checked value = fill value >>= utterance
        correct <- checked answer
        alternatives <- traverse checked distractors
        pure (correct, Just (contrast, alternatives))
  where
    utterance tree
        | checkedCategory tree == "Utt" = Right tree
        | otherwise = Left "Story passages must be utterances"

makeBlank :: StoryContrast -> InterlinearUtterance -> NonEmpty InterlinearUtterance -> Either Text StoryBlank
makeBlank contrast correct alternatives = do
    changed <- traverse changedCell alternatives
    index <- case nub (NE.toList (fmap fst changed)) of [one] -> Right one; _ -> Left "Story alternatives change different cells"
    focus <- maybe (Left "Story blank is out of range") Right (lookup index (zip [0..] (NE.toList (utteranceCells correct))))
    let cells = focus : NE.toList (fmap snd changed)
        surfaces = map cellSurface cells
    unless (length surfaces == length (nub surfaces)) (Left "Story choices have indistinguishable forms")
    case contrast of
        LexicalMeaning -> do
            concepts <- traverse (\cell -> case cell of InterlinearLexicalWord{cellConcept=concept} -> Right concept; _ -> Left "A lexical contrast needs lexical cells") cells
            unless (length (nub (map conceptRoot concepts)) == 1 && length (nub concepts) == length concepts
                && length (nub (map forms cells)) == 1) (Left "A lexical contrast must change the meaning and keep the grammatical form")
        GrammaticalMeaning -> do
            unless (all (sameIdentity focus) cells && all (not . null . forms) cells && length (nub (map forms cells)) == length cells)
                (Left "A grammatical contrast must keep the meaning and change the grammatical form")
    pure (StoryBlank index surfaces)
  where
    changedCell alternative = do
        unless (utteranceNaturalTranslation correct /= utteranceNaturalTranslation alternative) (Left "A distractor must not have the same meaning as the answer")
        let cells = NE.toList (utteranceCells correct)
            other = NE.toList (utteranceCells alternative)
        unless (length cells == length other) (Left "A story distractor changes the cell count")
        case [(index,y) | (index,(x,y)) <- zip [0..] (zip cells other),x /= y] of
            [change] -> Right change
            _ -> Left "A story distractor must change exactly one cell"
    forms InterlinearLexicalWord{cellLexicalFormTags=tags} = tags
    forms InterlinearGrammarWord{cellGrammarFormTags=tags} = NE.toList tags
    forms InterlinearPunctuation{} = []
    sameIdentity (InterlinearLexicalWord _ concept lemma inherent _ _) (InterlinearLexicalWord _ other otherLemma otherInherent _ _) =
        (concept,lemma,inherent) == (other,otherLemma,otherInherent)
    sameIdentity InterlinearGrammarWord{} InterlinearGrammarWord{} = True
    sameIdentity _ _ = False

shuffleStory :: AttemptSeed -> Story -> Story
shuffleStory seed story = story{storyPassages=fmap shuffleBeat (withSeeds seed (storyPassages story))}
  where
    shuffleBeat (beat, beatSeed) = beat{beatBlank=fmap reorder (beatBlank beat)}
      where reorder blank = blank{blankChoices=shuffle beatSeed (blankChoices blank)}

storyAnswer :: StoryBeat -> Maybe Text
storyAnswer beat = do
    blank <- beatBlank beat
    cellSurface <$> lookup (blankCell blank) (zip [0..] (NE.toList (utteranceCells (beatUtterance beat))))

storyValue :: Story -> Value
storyValue story = object ["title" .= storyTitle story,"passages" .= map beatValue (NE.toList (storyPassages story))]
  where beatValue beat = object ["utterance" .= utteranceValue (beatUtterance beat),"blank" .= fmap (\blank -> object ["cell" .= blankCell blank,"choices" .= blankChoices blank]) (beatBlank beat)]
