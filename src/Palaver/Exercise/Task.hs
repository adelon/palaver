module Palaver.Exercise.Task (
    TaskSpec (..), ExpressionSpec (..), ClozeSpec (..), ProductionOrthography (..),
    CommunicationCard (..), MeaningCard (..), MatchBoard (..), MatchPair (..), ArticleCard (..),
    ProductionCard (..), ClozeCard (..), WritingCard (..), prepareArticle, PreparedTask (..), TaskData (..), prepareTask, taskDependencies,
    PreparedExpression (..), prepareExpression, expressionReference,
    taskSkills, taskTaughtSkills, realizeTask, taskDataValue,
) where

import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson hiding (pairs)
import Data.Aeson.Types (Pair)
import Data.List (nub, permutations)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication
import Palaver.Content.Communication.Material
import Palaver.Language (Language (..), languageTag)
import Palaver.Content.Vocabulary
import Palaver.Content.Story
import Palaver.GF.Resources
import Palaver.Exercise.Attempt (AttemptSeed)
import Palaver.Exercise.Shuffle (choose, shuffle, splitSeed)
import Palaver.Exercise.Production (ProductionOrthography (..), orthographyText)
import Palaver.GF.BracketSpan (TokenSpan (..))
import Palaver.GF.Grammar
import Palaver.GF.Types (GFExpr (..))
import Palaver.Interaction.Types (Witness (..), PreparedPredication (..))
import Palaver.Script.Character

data ExpressionSpec = Word VocabId | IndefiniteNoun VocabId | DefiniteNoun VocabId
    | PredicateAdjective VocabId VocabId
    deriving stock (Eq, Show)
data ClozeSpec = ClozeSpec
    { clozeExpression :: ExpressionSpec
    , clozeFocus :: VocabId
    , clozeContrasts :: [(ExpressionSpec,VocabId)]
    , clozeSkills :: [Text]
    } deriving stock (Eq, Show)
data TaskSpec = MatchItems [ExpressionSpec] | Article VocabId | Produce ExpressionSpec ProductionOrthography | Cloze ClozeSpec
    | Describe VocabId VocabId [VocabId] | WriteCharacter ScriptCharacterRef
    | Communication CommunicationTask
    | ReadStory StorySpec
    deriving stock (Eq, Show)

data PreparedTask
    = PreparedCommunication CommunicationTask (Map Language Material)
    | PreparedStory (Map Language Story)
    | PreparedMatch [PreparedExpression]
    | PreparedArticle ArticleCard
    | PreparedProduction PreparedExpression ProductionOrthography
    | PreparedCloze ClozeFrame
    | PreparedDescription DescriptionFrame
    | PreparedWriting WritingItem StudyItem
    deriving stock (Eq, Show)

-- A cloze before realization. The cue chooses the prompt and the seed orders
-- the offered forms.
data ClozeFrame = ClozeFrame
    { frameExpression :: PreparedExpression
    , frameBefore :: Text, frameAnswer :: Text, frameAfter :: Text
    , frameContrasts :: [Text]
    } deriving stock (Eq, Show)

-- A description before realization. The cue and target choose the meaning
-- and model sentence from the surfaces.
data DescriptionFrame = DescriptionFrame
    { frameExpr :: GFExpr
    , frameSurfaces :: Map Language Text
    , frameSubject :: Text, frameAdjective :: Text, frameNounCue :: Text
    , frameWitnesses :: [Witness]
    } deriving stock (Eq, Show)

data PreparedExpression = PreparedExpression
    { expressionGrammar :: GrammarId
    , expressionTree :: CheckedExpr
    , expressionForms :: Map Language [Text]
    } deriving stock (Eq, Show)

expressionDependencies :: ExpressionSpec -> [VocabId]
expressionDependencies (Word item) = [item]
expressionDependencies (IndefiniteNoun item) = [item]
expressionDependencies (DefiniteNoun item) = [item]
expressionDependencies (PredicateAdjective noun adjective) = [noun,adjective]

data CommunicationCard = CommunicationCard
    { communicationCase :: CommunicationTask, cardMaterial :: Material }
    deriving stock (Eq, Show)

data MatchPair = MatchPair
    { matchKey :: Text, matchCueExpression :: Text, matchTargetExpression :: Text }
    deriving stock (Eq, Show)

instance ToJSON MatchPair where
    toJSON (MatchPair key cue target) = toJSON (key, cue, target)

data MatchBoard = MatchBoard { matchPairs :: [MatchPair], matchRightOrder :: [Text] }
    deriving stock (Eq, Show)

data MeaningCard = MeaningCard
    { meaningPrompt :: Text, meaningAnswers :: [Text], meaningPronunciation :: Maybe Text }
    deriving stock (Eq, Show)

data ArticleCard = ArticleCard
    { articleNoun :: Text, offeredArticles :: [Text], correctArticle :: Text }
    deriving stock (Eq, Show)

data ProductionCard = ProductionCard
    { productionPrompt :: Text
        , productionGrammar :: GrammarId
        , productionExpression :: Text
        , productionAnswers :: [Text]
        , productionOrthography :: ProductionOrthography
        }
    deriving stock (Eq, Show)

data ClozeCard = ClozeCard
    { clozePrompt :: Text, precedingWords :: Text, missingForm :: Text, followingWords :: Text, offeredForms :: [Text] }
    deriving stock (Eq, Show)

data WritingCard = WritingCard
    { scriptPrompt :: Text, scriptPronunciation :: Text, scriptCharacter :: Text
        , scriptAsset :: Text, scriptPosition :: Int, scriptCount :: Int }
    deriving stock (Eq, Show)

data TaskData
    = CommunicationData CommunicationCard
    | MeaningData MeaningCard
    | MatchData MatchBoard
    | ArticleData ArticleCard
    | ProductionData ProductionCard
    | ClozeData ClozeCard
    | WritingData WritingCard
    | StoryData Story
    | DescriptionData PreparedPredication
    deriving stock (Eq, Show)

taskDependencies :: TaskSpec -> [VocabId]
taskDependencies (Communication task) = communicationSlots task
taskDependencies ReadStory{} = []
taskDependencies (MatchItems items) = concatMap expressionDependencies items
taskDependencies (Article item) = [item]
taskDependencies (Produce item _) = expressionDependencies item
taskDependencies (Cloze spec) = nub (clozeFocus spec : expressionDependencies (clozeExpression spec)
    <> concat [focus : expressionDependencies expr | (expr,focus) <- clozeContrasts spec])
taskDependencies (Describe noun adjective contexts) = noun : adjective : contexts
taskDependencies (WriteCharacter _) = [] -- PreparedWriting resolves the phrase.
taskSkills :: TaskSpec -> [Text]
taskSkills (Communication task) = [communicationSkill task | communicationAssessment task /= Study]
taskSkills Article{} = ["articles"]
taskSkills Describe{} = ["descriptions"]
taskSkills (Cloze spec) = clozeSkills spec
taskSkills WriteCharacter{} = ["writing"]
taskSkills _ = []

-- Study tasks teach a skill by showing a worked model. Recall tasks require
-- their skills (taskSkills) to have been taught earlier.
taskTaughtSkills :: TaskSpec -> [Text]
taskTaughtSkills (Communication task) = [communicationSkill task | communicationAssessment task == Study]
taskTaughtSkills _ = []

prepareExpression :: Registry -> GrammarId -> Map Language Profile -> Map VocabId StudyItem
    -> ExpressionSpec -> IO (Either Text PreparedExpression)
prepareExpression registry grammarId profiles vocabulary spec = runExceptT $ case spec of
    Word ref -> do
        item <- get ref
        pure (PreparedExpression (itemGrammar item) (itemExpression item) (itemReferences item))
    IndefiniteNoun ref -> compose $ \g -> constituent ref >>= except . indefiniteNoun g
    DefiniteNoun ref -> compose $ \g -> constituent ref >>= except . definiteNoun g
    PredicateAdjective noun adjective -> compose $ \g -> do
        n <- constituent noun
        a <- constituent adjective
        except (predicateAdjective g n a)
  where
    get ref = except (maybe (Left ("Unknown expression item: " <> vocabKey ref)) Right (Map.lookup ref vocabulary))
    constituent ref = itemExpression <$> get ref
    compose build = do
        grammar <- except (registryGrammar registry grammarId)
        tree <- build grammar
        forms <- traverse (\p -> ExceptT (referenceForms grammar p tree)) profiles
        pure (PreparedExpression grammarId tree forms)

prepareArticle :: GrammarId -> Language -> StudyItem -> Either Text ArticleCard
prepareArticle grammar target item
    | itemGrammar item /= grammar = Left "Article item belongs to another grammar"
    | itemCategory item /= "N" = Left "Article practice requires a Swedish/German noun"
    | Just frame <- articleFrame target = case T.words (itemStudyForm item) of
        article:rest | not (null rest) ->
            if article `elem` articleChoices frame then Right (ArticleCard (T.unwords rest) (articleChoices frame) article)
            else Left "Unsupported article form"
        _ -> Left "Article construction has no cloze span"
    | otherwise = Left "Article practice requires a Swedish/German noun"

prepareTask :: Registry -> GrammarId -> Language -> Map Language Profile -> Map VocabId StudyItem
    -> Map ScriptCharacterRef WritingItem -> TaskSpec -> IO (Either Text PreparedTask)
prepareTask registry grammarId language profiles vocabulary writing spec = runExceptT $ do
    grammar <- except (registryGrammar registry grammarId)
    let get item = except (maybe (Left ("Unknown task item: " <> vocabKey item)) Right (Map.lookup item vocabulary))
        presentation = except (maybe (Left "Missing target profile") Right (Map.lookup target profiles))
        render p e = ExceptT (linearizeChecked grammar p e)
        expression spec' = ExceptT (prepareExpression registry grammarId profiles vocabulary spec')
        focusIn p prepared focus = do
            item <- get focus
            ensure (itemGrammar item == grammarId) "Cloze focus belongs to another grammar"
            (sentence,span') <- ExceptT (expressionSpan grammar p (expressionTree prepared) (itemExpression item))
            let tokens = T.words sentence
                before = T.unwords (take (spanStartToken span') tokens)
                middle = T.unwords (take (spanEndToken span' - spanStartToken span') (drop (spanStartToken span') tokens))
                after = T.unwords (drop (spanEndToken span') tokens)
            ensure (not (T.null middle)) "Empty cloze focus"
            pure (before,middle,after)
    case spec of
        ReadStory story -> PreparedStory <$> ExceptT (prepareStory registry language (Map.keys (Map.delete target profiles)) story)
        Communication task -> PreparedCommunication task <$> except (prepareCommunication registry vocabulary target (filter (/= target) (Map.keys profiles)) task)
        MatchItems refs -> do
            ensure (validBoardSize (length refs)) "Matching needs three to five pairs"
            items <- mapM expression refs
            let keys = map (checkedText . expressionTree) items
            ensure (keys == nub keys) "Matching keys must be distinct"
            mapM_ (\lang -> do
                labels <- mapM (except . expressionReference lang) items
                ensure (length labels == length (nub labels)) ("Matching labels collide in " <> languageTag lang)) (Map.keys profiles)
            pure (PreparedMatch items)
        Article ref -> PreparedArticle <$> (get ref >>= except . prepareArticle grammarId language)
        Produce spec' policy -> do
            ensure (policy /= AllowSwedishMarkOmission || target == Swedish) "Swedish mark omission requires a Swedish target"
            PreparedProduction <$> expression spec' <*> pure policy
        Cloze spec' -> do
            whole <- expression (clozeExpression spec')
            p <- presentation
            ensure (profileCodec p == SpacedText) "Cloze spans currently require a spaced-text profile"
            (before,correct,after) <- focusIn p whole (clozeFocus spec')
            wrong <- mapM (\(context,focus) -> do
                prepared <- expression context
                (_,form,_) <- focusIn p prepared focus
                pure form) (clozeContrasts spec')
            ensure (not (null wrong) && correct `notElem` wrong && wrong == nub wrong) "Cloze contrasts must differ from the answer and each other"
            pure (PreparedCloze ClozeFrame
                { frameExpression = whole, frameBefore = before, frameAnswer = correct
                , frameAfter = after, frameContrasts = wrong })
        Describe noun adjective contexts -> do
            ensure (language `elem` [German,Swedish]) "Description hints require German or Swedish"
            n <- get noun
            a <- get adjective
            ensure (itemGrammar a == grammarId) "Description adjective belongs to another grammar"
            ensure (itemCategory n == "N" && itemCategory a == "A") "Description requires a noun and adjective"
            p <- presentation
            let prepare nounItem = do
                    ensure (itemGrammar nounItem == grammarId) "Description noun belongs to another grammar"
                    expr <- except (predicateAdjective grammar (itemExpression nounItem) (itemExpression a))
                    subjectExpr <- except (definiteNoun grammar (itemExpression nounItem))
                    subject <- render p subjectExpr
                    (sentence,adjectiveSpan) <- ExceptT (expressionSpan grammar p expr (itemExpression a))
                    let adjectiveForm = T.unwords (take (spanEndToken adjectiveSpan - spanStartToken adjectiveSpan) (drop (spanStartToken adjectiveSpan) (T.words sentence)))
                    ensure (not (T.null adjectiveForm) && (subject <> " ") `T.isPrefixOf` sentence && adjectiveForm `T.isSuffixOf` sentence) "Unsupported description spans"
                    cueExpr <- except (indefiniteNoun grammar (itemExpression nounItem))
                    cue <- render p cueExpr
                    pure (expr, subject, Witness
                        { witnessExpr = GFExpr (checkedText expr), witnessSentence = sentence
                        , witnessAdjective = adjectiveForm, witnessCue = cue })
            (expr,subject,main) <- prepare n
            surfaces <- traverse (\q -> render q expr) profiles
            witnesses <- mapM (\ref -> do
                item <- get ref
                ensure (itemCategory item == "N") "Description context must be a noun"
                (_,_,witness) <- prepare item
                pure witness) contexts
            pure (PreparedDescription DescriptionFrame
                { frameExpr = witnessExpr main, frameSurfaces = surfaces, frameSubject = subject
                , frameAdjective = witnessAdjective main, frameNounCue = witnessCue main, frameWitnesses = witnesses })
        WriteCharacter ref -> do
            item <- except (maybe (Left "Unknown writing character") Right (Map.lookup ref writing))
            source <- get (writingPhrase item)
            ensure (target == Mandarin && itemPronunciation source /= Nothing) "Writing requires Mandarin phrase pronunciation"
            pure (PreparedWriting item source)
  where
    target = language
    ensure ok message = except (if ok then Right () else Left message)

realizeTask :: Language -> Language -> AttemptSeed -> PreparedTask -> Either Text TaskData
realizeTask target cue seed task = case task of
    PreparedStory presentations -> StoryData . shuffleStory seed <$> maybe (Left "Missing story cue") Right (Map.lookup cue presentations)
    PreparedCommunication selected presentations -> CommunicationData . CommunicationCard selected <$> maybe (Left "Missing communication cue") Right (Map.lookup cue presentations)
    PreparedMatch items -> do
        let (leftSeed, rightSeed) = splitSeed seed
        pairs <- traverse pair (shuffle leftSeed items)
        let keys = map matchKey pairs
            -- Brute force is fine: validBoardSize allows at most five pairs,
            -- so there are at most 120 orders.
            orders = [order | order <- permutations keys,and (zipWith (/=) keys order)]
        case NE.nonEmpty orders of
            Just legal -> pure (MatchData (MatchBoard pairs (choose rightSeed legal)))
            Nothing -> Left "No unaligned matching order"
      where pair item = MatchPair (checkedText (expressionTree item)) <$> expressionReference cue item <*> expressionReference target item
    PreparedArticle card -> Right (ArticleData card{offeredArticles=shuffle seed (offeredArticles card)})
    PreparedProduction item policy -> do
        prompt <- expressionReference cue item
        answers <- lookupForms target (expressionForms item)
        pure . ProductionData $ ProductionCard
            { productionPrompt = prompt
            , productionGrammar = expressionGrammar item
            , productionExpression = checkedText (expressionTree item)
            , productionAnswers = answers
            , productionOrthography = policy
            }
    PreparedCloze frame -> do
        prompt <- expressionReference cue (frameExpression frame)
        pure . ClozeData $ ClozeCard
            { clozePrompt = prompt, precedingWords = frameBefore frame, missingForm = frameAnswer frame
            , followingWords = frameAfter frame, offeredForms = shuffle seed (frameAnswer frame : frameContrasts frame) }
    PreparedDescription frame -> do
        meaning <- lookupSurface cue (frameSurfaces frame)
        sentence <- lookupSurface target (frameSurfaces frame)
        pure (DescriptionData PreparedPredication
            { predicationExpr = frameExpr frame, predicationMeaning = meaning, predicationSentence = sentence
            , predicationSubject = frameSubject frame, predicationAdjective = frameAdjective frame
            , predicationCue = frameNounCue frame, predicationWitnesses = frameWitnesses frame })
    PreparedWriting item phrase -> do
        prompt <- referenceFor cue phrase
        reading <- maybe (Left "Missing pinyin") Right (itemPronunciation phrase)
        pure . WritingData $ WritingCard
            { scriptPrompt = prompt, scriptPronunciation = reading, scriptCharacter = writingCharacter item
            , scriptAsset = unScriptCharacterRef (writingRef item)
            , scriptPosition = writingPosition item, scriptCount = writingLength item }
  where
    lookupForms language forms = maybe (Left "Missing answer forms") Right (Map.lookup language forms)
    lookupSurface language surfaces = maybe (Left "Missing description presentation") Right (Map.lookup language surfaces)

taskKind :: TaskData -> Text
taskKind CommunicationData{} = "communication"
taskKind StoryData{} = "story"
taskKind MeaningData{} = "meaning"
taskKind MatchData{} = "match"
taskKind ArticleData{} = "gender"
taskKind ProductionData{} = "production"
taskKind ClozeData{} = "cloze"
taskKind DescriptionData{} = "description"
taskKind WritingData{} = "writing"

taskDataValue :: TaskData -> Value
taskDataValue task = object ("version" .= (8 :: Int) : taskFields task)

taskFields :: TaskData -> [Pair]
taskFields task = "kind" .= taskKind task : case task of
    StoryData story -> ["story" .= storyValue story]
    CommunicationData (CommunicationCard selected material) -> ["case" .= communicationValue selected,"material" .= materialValue material]
    MeaningData (MeaningCard prompt answers pronunciation) -> ["prompt" .= prompt, "answers" .= answers, "pronunciation" .= pronunciation]
    MatchData (MatchBoard pairs order) -> ["pairs" .= pairs,"rightOrder" .= order]
    ArticleData (ArticleCard noun choices correct) -> ["noun" .= noun, "choices" .= choices, "correct" .= correct]
    ProductionData ProductionCard{productionPrompt,productionGrammar,productionExpression,productionAnswers,productionOrthography} ->
        ["prompt" .= productionPrompt,"grammar" .= grammarIdText productionGrammar,"expr" .= productionExpression
        ,"answers" .= productionAnswers,"orthography" .= orthographyText productionOrthography]
    ClozeData (ClozeCard prompt before correct after choices) -> ["prompt" .= prompt,"before" .= before,"correct" .= correct,"after" .= after,"choices" .= choices]
    DescriptionData predication -> ["predication" .= predication]
    WritingData (WritingCard prompt pinyin character ref position count) -> ["prompt" .= prompt, "pinyin" .= pinyin, "character" .= character, "ref" .= ref, "position" .= position, "count" .= count]

validBoardSize :: Int -> Bool
validBoardSize n = n >= 3 && n <= 5

expressionReference :: Language -> PreparedExpression -> Either Text Text
expressionReference language item = case Map.lookup language (expressionForms item) of
    Just (value:_) -> Right value
    _ -> Left ("Missing expression reference for " <> languageTag language)
