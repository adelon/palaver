module Palaver.Content.Compile (loadResources, compileCourse, compileCatalogue, constructionSamples) where

import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Aeson (Value, eitherDecodeStrict', withObject, (.:))
import Data.Aeson.Types (parseEither, Parser)
import Data.List (nub)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday (everydayModel, questionIn, formatUtterance)
import Palaver.Content.Communication.Everyday.Case (CueSource (ModelCue), EverydayCase, EverydayForms (..), caseForms)
import Palaver.Content.Example (prepareExample)
import Palaver.Content.Communication.Material
    (Material, Assessment (Study, TypedRecall), Classification (Achieved), MaterialPart (..), Utterance (..),
     materialContext, classifyAnswer, validateContrasts)
import Palaver.Content.Course.Internal
import Palaver.Content.Vocabulary
import Palaver.Exercise.Task
import Palaver.GF.Grammar
import Palaver.Language (Language (Mandarin), languageTag)
import Palaver.GF.Presentation (Presentation (..))
import Palaver.GF.Resources
import Palaver.GF.Inventory
import Palaver.Script.Character
import Palaver.Types.Slug (isSafeSlug)
import Paths_palaver (getDataFileName)

require :: Bool -> Text -> ExceptT Text IO ()
require ok message = unless ok (throwE message)
unique :: Ord k => Text -> [(k,v)] -> Either Text (Map k v)
unique label entries = if length entries == Map.size result then Right result else Left ("Duplicate " <> label)
  where result = Map.fromList entries

vocabularyExpression :: CourseDefinition cues -> Map Text (GrammarId,Text) -> VocabId -> Either Text (GrammarId,Text)
vocabularyExpression source _ (LexicalItem symbol) = Right (sourceGrammar source,symbol)
vocabularyExpression _ named (NamedItem key) = maybe (Left ("Unknown named vocabulary " <> key)) Right (Map.lookup key named)

resolveDeclarations :: CourseSource -> Either Text ResolvedSource
resolveDeclarations source = first ((unCourseId (sourceId source) <> ": ") <>) $ do
    let cues = NE.toList (sourceCues source)
    unless (length cues == length (nub cues) && sourceDefaultCue source `elem` cues && sourceTarget source `notElem` cues)
        (Left "Invalid cue/default presentations")
    units <- traverse resolveUnit (sourceUnits source)
    pure source{sourceUnits=units}
  where
    resolveUnit unit = do
        lessons <- traverse resolveLesson (unitLessons unit)
        pure unit{unitLessons=lessons}
    resolveLesson lesson = do
        let allCues = sourceCues source
            validate declared = unless (length declared == length (nub (NE.toList declared)) && all (`elem` allCues) declared)
                (Left ("Invalid lesson presentations: " <> unLessonId (lessonId lesson)))
        available <- case lessonCues lesson of
            AllCues -> Right allCues
            OnlyCues cues -> cues <$ validate cues
            ExceptCues excluded -> do
                validate excluded
                maybe (Left ("No remaining cue for lesson " <> unLessonId (lessonId lesson))) Right
                    (NE.nonEmpty (filter (`notElem` excluded) (NE.toList allCues)))
        unless (lessonTrack lesson /= CourseLesson || all (`elem` available) (sourceCues source))
            (Left ("Main lesson lacks a course cue: " <> unLessonId (lessonId lesson)))
        pure lesson{lessonCues=available}

compileCatalogue :: GrammarPaths -> [CourseSource] -> IO (Either Text (Registry,[CompiledCourse]))
compileCatalogue paths declarations = runExceptT $ do
    sources <- except (traverse resolveDeclarations declarations)
    registry <- ExceptT (loadResolvedResources paths sources)
    compiled <- traverse (ExceptT . compileResolvedCourse registry) sources
    pure (registry,compiled)

loadResources :: GrammarPaths -> [CourseSource] -> IO (Either Text Registry)
loadResources paths declarations = runExceptT $ do
    sources <- except (traverse resolveDeclarations declarations)
    ExceptT (loadResolvedResources paths sources)

loadResolvedResources :: GrammarPaths -> [ResolvedSource] -> IO (Either Text Registry)
loadResolvedResources paths sources = runExceptT $ do
    requests <- except (Set.unions <$> traverse courseRequests sources)
    let storyGrammars = [StoryGrammar | source <- sources, lesson <- sourceLessons source, (_,Task ReadStory{}) <- NE.toList (lessonSteps lesson)]
        requiredGrammars = Set.fromList (map sourceGrammar sources <> storyGrammars <> [grammarId | GrammarRequest grammarId _ _ <- Set.toList requests])
    registry <- ExceptT (loadRegistry paths requiredGrammars)
    ExceptT (resolveRequests registry requests)

courseRequests :: ResolvedSource -> Either Text (Set.Set GrammarRequest)
courseRequests source = do
    named <- unique "named vocabulary ID" (sourceNamedItems source)
    items <- traverse (vocabularyExpression source named) (Set.toList (sourceVocabulary source))
    let target = sourceTarget source
        cues = NE.toList (sourceCues source)
        profiles = map Natural (target : cues) <> [MandarinPinyin | target == Mandarin]
        vocabulary = Set.fromList [GrammarRequest grammarId lang expr | (grammarId,expr) <- items, lang <- profiles]
        tasks = [(NE.toList (lessonCues lesson),task)
                | lesson <- sourceLessons source, (_,Task (Communication task)) <- NE.toList (lessonSteps lesson)]
        checks = [(cues,task) | (_,entries) <- sourceUnitChecks source, (_,task) <- NE.toList entries]
    reviews <- fmap concat $ forM [(recipe,gate) | ConstructionRecipe _ recipe gate <- sourceReviewRecipes source] $ \(recipe,gate) -> do
        locales <- sourceGateCues source gate
        cases <- recipeCases recipe
        pure [(locales,task) | task <- cases]
    pure (Set.unions (vocabulary : [communicationRequests target locales task | (locales,task) <- tasks <> reviews <> checks]))

compileCourse :: Registry -> CourseSource -> IO (Either Text CompiledCourse)
compileCourse registry declaration = runExceptT $ except (resolveDeclarations declaration) >>= ExceptT . compileResolvedCourse registry

compileResolvedCourse :: Registry -> ResolvedSource -> IO (Either Text CompiledCourse)
compileResolvedCourse registry source = fmap (first ((unCourseId (sourceId source) <> ": ") <>)) $ runExceptT $ do
    require (isSafeSlug (unCourseId (sourceId source))) "Invalid course ID"
    pools <- except (unique "pool ID" (sourcePools source))
    named <- except (unique "named vocabulary ID" (sourceNamedItems source))
    loadedCourseGrammar <- except (registryGrammar registry (sourceGrammar source))
    require (all isSafeSlug (Map.keys named)) "Invalid named vocabulary ID"
    intents <- except (unique "item intent" (sourceIntents source))
    let target = sourceTarget source
        cues = NE.toList (sourceCues source)
        langs = target : cues
        lessons = sourceLessons source
        assigned = sourceVocabulary source
        profileFor lang = except (registryProfile registry (sourceGrammar source) (Natural lang))
        candidates = Map.fromList [(candidateFunction c,candidateSupported c) | c <- inventory loadedCourseGrammar]
    require (Map.keysSet intents `Set.isSubsetOf` assigned) "Intent cue names an unassigned item"
    require (Set.map NamedItem (Map.keysSet named) `Set.isSubsetOf` assigned) "Named vocabulary has no introduction"
    require (all (all (`Set.member` assigned)) pools) "Pool contains an unassigned item"
    require (all (isSafeSlug . unUnitId . unitId) (NE.toList (sourceUnits source))) "Invalid unit ID"
    targetProfile <- profileFor target
    cueProfiles <- forM cues $ \cue -> (cue,) <$> profileFor cue
    let profiles = Map.fromList ((target,targetProfile) : cueProfiles)
    _ <- except (unique "unit ID" [(unitId u,()) | u <- NE.toList (sourceUnits source)])
    lessonsById <- except (unique "lesson ID" [(lessonId l,l) | l <- lessons])
    forM_ lessons $ \lesson -> do
        require (isSafeSlug (unLessonId (lessonId lesson))) "Invalid lesson ID"
        forM_ (lessonSteps lesson) (except . parseStepId . unStepId . fst)
        _ <- except (unique "step ID" (NE.toList (lessonSteps lesson)))
        require (length (nub (map helpId (lessonHelp lesson))) == length (lessonHelp lesson)) "Duplicate lesson help"
        require (length (nub (lessonRequires lesson)) == length (lessonRequires lesson)) "Duplicate lesson requirement"
        _ <- except (unique "lesson note step" (lessonNotes lesson))
        forM_ (lessonNotes lesson) $ \(sid,_) ->
            require (case lookup sid (NE.toList (lessonSteps lesson)) of
                Just (Task (Communication task)) -> communicationAssessment task == Study
                _ -> False) ("Lesson note needs a study example: " <> unLessonId (lessonId lesson) <> "/" <> unStepId sid)
        require (null (lessonSkills lesson) || not (null (lessonHelp lesson))) "A lesson that teaches skills needs lesson help"
    require (any ((== CourseLesson) . lessonTrack) lessons) "Course has no main lessons"
    (defaultEdition,editions) <- except (compileEditions source)
    intentsByItem <- except $ Map.traverseWithKey (\item note -> do
        resolve <- compileTranslation OptionalUsage (vocabKey item <> "/usage") note
        values <- forM cues $ \cue -> (cue,) <$> resolve cue
        pure (Map.fromList [(cue,value) | (cue,value) <- values, not (T.null (T.strip value))])) intents
    phraseDeclarations <- fmap concat $ forM lessons $ \lesson -> do
        _ <- except (unique "phrase introduction step" [(sid,()) | (sid,_,_) <- lessonPhraseIntroductions lesson])
        forM (lessonPhraseIntroductions lesson) $ \(sid,item,family) -> do
            selected <- except $ case lookup sid (NE.toList (lessonSteps lesson)) of
                Just (Task (Communication (EverydayTask selected Study))) -> Right selected
                _ -> Left "A phrase introduction must point to an everyday study step"
            let forms = caseForms selected
            require (null (contextQuestions forms) && cueSource forms == ModelCue)
                "Phrase vocabulary must be understandable without a context question or cue label"
            pure (family,(item,selected))
    phraseFamilies <- except (unique "phrase review family" phraseDeclarations)
    phraseItems <- except (unique "phrase vocabulary" [(item,selected) | (_,(item,selected)) <- phraseDeclarations])
    require (Map.keysSet phraseFamilies `Set.isSubsetOf` Set.fromList [family | ConstructionRecipe family _ _ <- sourceReviewRecipes source])
        "Phrase vocabulary has no matching review family"
    vocab <- fmap Map.fromList $ forM (Set.toList assigned) $ \item -> do
        (grammarId,exprSource) <- except (vocabularyExpression source named item)
        case item of
            LexicalItem symbol -> do
                require (Map.lookup symbol candidates == Just True) ("Unsupported lexical candidate " <> symbol)
            NamedItem _ -> pure ()
        grammar <- except (registryGrammar registry grammarId)
        expr <- except (checkExpression grammar exprSource)
        let request lang = GrammarRequest grammarId lang exprSource
            usage = Map.findWithDefault Map.empty item intentsByItem
        (refs,studyForm,pronunciation) <- case Map.lookup item phraseItems of
            Just selected -> do
                let forms = caseForms selected
                expected <- except (checkExpression grammar (modelForm forms))
                require (grammarId == EverydayGrammar && expr == expected) "Phrase vocabulary does not match its teaching model"
                model <- except (everydayModel registry target forms)
                cueRefs <- except $ forM cues $ \cue -> do
                    surface <- preparedSurface registry (request (Natural cue))
                    pure (cue,[formatUtterance (questionIn (modelPunctuation forms) cue) (Natural cue) surface])
                let text = utteranceText model
                pure ((target,[text]) : cueRefs,text,utterancePronunciation model)
            Nothing -> do
                references <- except $ forM langs $ \lang -> (lang,) <$> preparedReferences registry (request (Natural lang))
                display <- case (checkedCategory expr,articleFrame (sourceTarget source)) of
                  ("N",Just frame) -> do
                    tree <- except (nounArticleTree frame grammar expr)
                    presentation <- except (registryProfile registry grammarId (Natural target))
                    ExceptT (linearizeChecked grammar presentation tree)
                  _ -> except (preparedSurface registry (request (Natural target)))
                reading <- except $ if target == Mandarin
                    then Just <$> preparedSurface registry (request MandarinPinyin)
                    else pure Nothing
                pure (references,display,reading)
        pure (item,StudyItem item grammarId expr (Map.fromList refs) studyForm pronunciation usage)
    let expressions = Set.fromList [(itemGrammar item,checkedText (itemExpression item)) | item <- Map.elems vocab]
    require (Set.size expressions == Map.size vocab) "Duplicate vocabulary expression"
    forM_ cues $ \cue -> do
        signatures <- forM (Map.elems vocab) $ \item -> do
            prompt <- except (referenceFor cue item)
            let intent = Map.findWithDefault "" cue (itemIntent item)
            pure ((prompt,intent), Map.findWithDefault [] (sourceTarget source) (itemReferences item))
        forM_ (Map.toList (Map.fromListWith (<>) [(signature,[answers]) | (signature,answers) <- signatures])) $ \((prompt,_),answers) ->
            require (length (nub answers) == 1) ("Ambiguous meaning cue in " <> languageTag cue <> ": " <> prompt)
    writing <- deriveWriting source vocab
    let ensureGate gate skills = do
            lesson <- maybe (throwE ("Unknown unlock lesson " <> unLessonId gate)) pure (Map.lookup gate lessonsById)
            let objectives = lessonSkills lesson <> lessonRequires lesson <>
                    concat [taskTaughtSkills spec <> taskSkills spec | (_,Task spec) <- NE.toList (lessonSteps lesson)]
            forM_ skills $ \skill -> require (skill `elem` objectives)
                ("Lesson " <> unLessonId gate <> " unlocks a review that needs skill " <> skill
                    <> ", which the lesson doesn't teach or require")
    constructionDeclarations <- mergeReviewDeclarations
        [(family,(recipe,gate)) | ConstructionRecipe family recipe gate <- sourceReviewRecipes source]
    constructions <- forM (Map.toAscList constructionDeclarations) $ \(family,(recipe,gate)) -> do
        require (isSafeSlug (unReviewFamilyId family)) "Invalid construction family ID"
        variants <- except (recipeCases recipe)
        ensureGate gate (nub (map communicationSkill variants))
        locales <- except (sourceGateCues source gate)
        require (all (all (`Set.member` assigned) . communicationSlots) variants) "Unassigned construction teaching slot"
        let phrase = Map.lookup family phraseFamilies
        forM_ phrase $ \(_,selected) ->
            require (case variants of [EverydayTask actual _] -> actual == selected; _ -> False)
                "A phrase must share exactly its own communicative review objective"
        preparedCases <- except $ forM variants $ \task ->
            (task,) <$> prepareCommunication registry vocab (sourceTarget source) locales task
        pure ConstructionReview
            { constructionFamily = family
            , constructionRecipe = recipe
            , constructionGate = gate
            , constructionPhrase = fst <$> phrase
            , constructionCases = preparedCases
            }
    extras <- fmap concat $ forM (sourceReviewRecipes source) $ \recipe -> case recipe of
        ConstructionRecipe{} -> pure []
        ArticleRecipe items gate skills -> do
            require ("articles" `elem` skills) "Gender review must declare article instruction"
            ensureGate gate skills
            forM items $ \item -> do
                noun <- maybe (throwE "Unassigned gender item") pure (Map.lookup item vocab)
                ArticleReview item gate <$> except (prepareArticle (sourceGrammar source) (sourceTarget source) noun)
        WritingRecipe items gate skills -> do
            require ("writing" `elem` skills) "Writing review must declare writing instruction"
            ensureGate gate skills
            require (all (`Set.member` assigned) items) "Unassigned writing phrase"
            pure [HandwritingReview item gate | item <- Map.elems writing, writingPhrase item `elem` items]
    let declarations = map MeaningReview (Set.toList (Set.difference assigned (Map.keysSet phraseItems))) <> constructions <> extras
    reviews <- mergeReviewDeclarations [(reviewId spec,spec) | spec <- declarations]
    vocabularyByLesson <- fmap Map.fromList $ forM lessons $ \lesson -> do
        items <- fmap (nub . concat) (mapM (stepVocabulary writing . snd) (NE.toList (lessonSteps lesson)))
        require (all (`Map.member` vocab) items) ("Unassigned lesson vocabulary: " <> unLessonId (lessonId lesson))
        pure (lessonId lesson,items)
    (prepared,prerequisites) <- walkTasks profiles vocab writing vocabularyByLesson lessons Map.empty
    examples <- forM lessons $ \lesson -> do
        let presentations = Map.restrictKeys profiles (Set.fromList (sourceTarget source : NE.toList (lessonCues lesson)))
        values <- forM (lessonExamples lesson) $ \example -> ExceptT $
            fmap (first (("Example in " <> unLessonId (lessonId lesson) <> ": ") <>))
                (prepareExample registry (sourceGrammar source) (sourceTarget source) presentations vocab example)
        pure (lessonId lesson,values)
    forM_ (Map.toList prerequisites) $ \(key,required) -> do
        when (key `elem` [lessonId l | l <- lessons,lessonTrack l == CourseLesson]) $
            require (all (`elem` [lessonId l | l <- lessons,lessonTrack l == CourseLesson]) required)
                ("Main lesson depends on an optional activity: " <> unLessonId key)
        locales <- except (sourceGateCues source key)
        forM_ required $ \gate -> do
            supported <- except (sourceGateCues source gate)
            require (all (`elem` supported) locales) ("Prerequisite lacks a lesson's cue language: " <> unLessonId key <> " requires " <> unLessonId gate)
    checks <- except (compileUnitChecks registry source vocab phraseItems)
    let warnings = ["Large introduction block in " <> unLessonId (lessonId l) | l <- lessons, longestIntro (map snd (NE.toList (lessonSteps l))) > 8]
        course = CompiledCourse
            { courseId = sourceId source
            , courseTarget = sourceTarget source
            , courseDefaultCue = sourceDefaultCue source
            , courseEdition = defaultEdition, courseEditions = editions
            , courseVocabulary = vocab
            , courseReviews = reviews
            , courseCues = sourceCues source
            , courseTargetProfile = targetProfile
            , courseTasks = Map.fromList prepared
            , coursePools = pools
            , courseWarnings = warnings
            , courseGrammar = sourceGrammar source
            , coursePrerequisites = prerequisites
            , courseLessonVocabulary = vocabularyByLesson
            , courseExamples = Map.fromList examples
            , courseUnitChecks = checks
            }
        presentations = [materials | (_,_,_,materials) <- constructionSamples course] <> [materials | (_,PreparedCommunication _ materials) <- prepared]
    forM_ cues $ \cue -> except (validateContrasts [material | materials <- presentations, Just material <- [Map.lookup cue materials]])
    pure course
  where
    mergeReviewDeclarations :: (Ord key, Eq spec) => [(key,spec)] -> ExceptT Text IO (Map key spec)
    mergeReviewDeclarations = foldM insert Map.empty
      where
        insert specs (key,spec) = case Map.lookup key specs of
            Just old | old /= spec -> throwE "Conflicting review declarations"
            _ -> pure (Map.insert key spec specs)
    stepVocabulary _ (Introduce item) = pure [item]
    stepVocabulary writing (Task (WriteCharacter ref)) = except
        (maybe (Left "Unknown writing character") (Right . pure . writingPhrase) (Map.lookup ref writing))
    stepVocabulary _ (Task spec) = pure (taskDependencies spec)
    walkTasks _ _ _ _ [] _ = pure ([],Map.empty)
    walkTasks profiles vocab writing vocabularyByLesson (lesson:rest) skills = do
        prior <- forM (lessonRequires lesson) $ \skill -> except
            (maybe (Left ("Missing prerequisite objective: " <> unLessonId (lessonId lesson) <> "/" <> skill)) Right (Map.lookup skill skills))
        let presentations = Map.restrictKeys profiles (Set.fromList (sourceTarget source : NE.toList (lessonCues lesson)))
            availableSkills = Map.union (Map.fromList [(skill,lessonId lesson) | skill <- lessonSkills lesson]) skills
            authored = Set.fromList (lessonVocabulary lesson)
            -- Words the lesson uses but doesn't introduce get a study card at
            -- the start of the run (see guidedPlan).
            preparedWords = Set.fromList (Map.findWithDefault [] (lessonId lesson) vocabularyByLesson) `Set.difference` authored
        (steps,_,taught,required) <- foldM (walkStep presentations vocab writing lesson)
            ([],preparedWords,availableSkills,Set.fromList prior) (lessonSteps lesson)
        (following,prerequisites) <- walkTasks profiles vocab writing vocabularyByLesson rest taught
        pure (steps <> following,Map.insert (lessonId lesson) (Set.toAscList required) prerequisites)
    walkStep profiles vocab writing lesson (prepared,known,taught,required) (sid,step) = do
        let lid = lessonId lesson
        case step of
            Introduce item -> pure (prepared,Set.insert item known,taught,required)
            Task spec -> do
                dependencies <- stepVocabulary writing (Task spec)
                require (all (`Set.member` known) dependencies) ("Task precedes its vocabulary introduction: " <> unLessonId lid <> "/" <> unStepId sid)
                skillLessons <- forM (taskSkills spec) $ \skill -> except (maybe (Left ("Untaught task skill: " <> unLessonId lid <> "/" <> unStepId sid)) Right (Map.lookup skill taught))
                task <- ExceptT (prepareTask registry (sourceGrammar source) (sourceTarget source) profiles vocab writing spec)
                let prerequisites = Set.delete lid (Set.fromList skillLessons)
                let after = Map.union (Map.fromList [(skill,lid) | skill <- taskTaughtSkills spec]) taught
                let afterWords = maybe known (`Set.insert` known) (taughtPhraseAt lesson sid)
                pure (prepared <> [((lid,sid),task)],afterWords,after,Set.union required prerequisites)

-- Each edition shares steps and task material. For a lesson outside its cue
-- list, the catalogue carries the title in the default or first supported cue.
compileEditions :: ResolvedSource -> Either Text (CourseEdition, Map Language CourseEdition)
compileEditions source = do
    title <- required "title" (sourceTitle source)
    goal <- required "goal" (sourceGoal source)
    units <- traverse prepareUnit (sourceUnits source)
    let edition cue = do
            name <- title cue
            objective <- goal cue
            published <- traverse ($ cue) units
            let index = Map.fromList [(lessonId lesson,lesson) | unit <- NE.toList published, lesson <- NE.toList (unitLessons unit)]
            pure (CourseEdition name objective published index)
    editions <- traverse (\cue -> (cue,) <$> edition cue) (sourceCues source)
    let table = Map.fromList (NE.toList editions)
    def <- maybe (Left "Missing default course edition") Right (Map.lookup (sourceDefaultCue source) table)
    pure (def,table)
  where
    required = compileTranslation RequiredText
    select available cue
        | cue `elem` available = cue
        | sourceDefaultCue source `elem` available = sourceDefaultCue source
        | otherwise = NE.head available
    prepareUnit unit = do
        let prefix = unUnitId (unitId unit) <> "/"
            visible = unitLessons unit >>= lessonCues
        title <- required (prefix <> "title") (unitTitle unit)
        goal <- required (prefix <> "goal") (unitGoal unit)
        lessons <- traverse (prepareLesson prefix) (unitLessons unit)
        pure $ \cue -> UnitSource (unitId unit) <$> title (select visible cue)
            <*> goal (select visible cue) <*> traverse ($ cue) lessons
    prepareLesson prefix lesson = do
        let path = prefix <> unLessonId (lessonId lesson) <> "/"
            available = lessonCues lesson
        title <- required (path <> "title") (lessonTitle lesson)
        entries <- forM (lessonHelp lesson) $ \entry -> do
            resolve <- required (path <> helpId entry) (helpText entry)
            pure $ \cue -> (\value -> entry{helpText=value}) <$> resolve cue
        pure $ \preferred -> do
            let cue = select available preferred
            name <- title cue
            help <- traverse ($ cue) entries
            pure lesson{lessonTitle=name,lessonHelp=help,lessonCues=available}

compileUnitChecks :: Registry -> ResolvedSource -> Map VocabId StudyItem -> Map VocabId EverydayCase
    -> Either Text (Map UnitId (NE.NonEmpty UnitCheckExercise))
compileUnitChecks registry source vocabulary phraseItems = do
    declarations <- unique "unit check" (sourceUnitChecks source)
    Map.traverseWithKey prepare declarations
  where
    prepare key entries = do
        unit <- maybe (Left ("Unknown check unit: " <> unUnitId key)) Right
            (lookup key [(unitId u,u) | u <- NE.toList (sourceUnits source)])
        let lessons = filter ((== CourseLesson) . lessonTrack) (NE.toList (unitLessons unit))
            references = NE.toList entries
        unless (not (null lessons)) (Left "Unit check has no main lessons")
        unless (length references == length (nub references)) (Left "Duplicate unit check exercise")
        prepared <- forM entries $ \(lid,task) -> do
            lesson <- maybe (Left "Unit check exercise is outside its main lessons") Right
                (lookup lid [(lessonId l,l) | l <- lessons])
            unless (communicationAssessment task == TypedRecall) (Left "Unit check requires a typed communication exercise")
            let taught = [typed selected | (_,Task (Communication selected)) <- NE.toList (lessonSteps lesson)]
                introduced = [item | (_,Introduce item) <- NE.toList (lessonSteps lesson)]
            unless (task `elem` taught || case task of PhraseTask item _ -> item `elem` introduced; _ -> False)
                (Left "Unit check assesses an untaught meaning")
            let phrases = case task of
                    EverydayTask selected _ -> [item | (_,item,_) <- lessonPhraseIntroductions lesson, Map.lookup item phraseItems == Just selected]
                    _ -> []
            UnitCheckExercise lid task (nub (demonstratedVocabulary task <> phrases)) <$>
                prepareCommunication registry vocabulary (sourceTarget source) (NE.toList (sourceCues source)) task
        forM_ lessons $ \lesson -> do
            let assessed = [task | (lid,task) <- references,lid == lessonId lesson]
                wordsAssessed = concatMap demonstratedVocabulary assessed
                word item = unless (item `elem` wordsAssessed) (Left "Unit check omits taught vocabulary")
                expression (Word item) = word item
                expression _ = Left "Unit checks can only cover single words in matching and production exercises"
            unless (not (null assessed)) (Left "Unit check omits a main lesson")
            forM_ (NE.toList (lessonSteps lesson)) $ \(_,step) -> case step of
                Introduce item -> word item
                Task (Communication task) -> unless (typed task `elem` assessed) (Left "Unit check omits a taught meaning")
                Task (MatchItems items) -> mapM_ expression items
                Task (Produce item _) -> expression item
                _ -> Left "Unit checks can't cover this kind of exercise"
        forM_ (NE.toList (sourceCues source)) $ \cue -> do
            materials <- traverse (maybe (Left "Missing unit check presentation") Right . Map.lookup cue . checkPresentations) (NE.toList prepared)
            let checkContext _ [] = pure ()
                checkContext earlier (material:rest) = do
                    let visible = earlier <> [utteranceText u | Uttered u <- materialContext material
                            ,utteranceLanguage u == sourceTarget source]
                    unless (all ((/= Just Achieved) . classifyAnswer material) visible)
                        (Left "Unit check reveals an answer in dialogue context")
                    checkContext visible rest
            checkContext [] materials
        pure prepared
    typed (EverydayTask selected _) = EverydayTask selected TypedRecall
    typed (ResponseTask objective selected _) = ResponseTask objective selected TypedRecall
    typed (AddressTask objective selected _) = AddressTask objective selected TypedRecall
    typed (PhraseTask item _) = PhraseTask item TypedRecall

longestIntro :: [LessonStep] -> Int
longestIntro = snd . foldl (\(current,longest) step -> case step of Introduce _ -> (current+1,max longest (current+1)); _ -> (0,longest)) (0,0)

deriveWriting :: ResolvedSource -> Map VocabId StudyItem -> ExceptT Text IO (Map ScriptCharacterRef WritingItem)
deriveWriting source vocabulary
    | null phrases = pure Map.empty
    | otherwise = do
        require (sourceTarget source == Mandarin) "Writing supports Mandarin only"
        path <- liftIO (getDataFileName "static/hanzi-phrasebook.json")
        bytes <- liftIO (BS.readFile path)
        assets <- except (first T.pack (eitherDecodeStrict' bytes :: Either String (Map Text Value)))
        occurrences <- fmap concat $ forM phrases $ \ref -> do
            item <- except (maybe (Left "Unknown writing phrase") Right (Map.lookup ref vocabulary))
            phrase <- except (referenceFor Mandarin item)
            require (itemPronunciation item /= Nothing) "Writing phrase needs pronunciation"
            forM (zip [1..] (T.unpack phrase)) $ \(position,char) -> do
                let character = T.singleton char
                asset <- except (maybe (Left ("Missing stroke data: " <> character)) Right (Map.lookup character assets))
                except (first (T.pack . ((T.unpack character <> ": ") <>)) (parseEither validateStrokeData asset))
                pure (characterRef char, WritingItem (characterRef char) character ref position (T.length phrase))
        pure (foldl (\table (key,item) -> Map.insertWith (\_ old -> old) key item table) Map.empty occurrences)
  where phrases = nub (concat [items | WritingRecipe items _ _ <- sourceReviewRecipes source])

validateStrokeData :: Value -> Parser ()
validateStrokeData = withObject "stroke data" $ \o -> do
    strokes <- o .: "strokes" :: Parser [Text]
    medians <- o .: "medians" :: Parser [[[Double]]]
    unless (not (null strokes) && all (not . T.null) strokes && length medians == length strokes && all (\points -> length points >= 2 && all ((== 2) . length) points) medians) (fail "Invalid pinned stroke/median data")

constructionSamples :: CompiledCourse -> [(ReviewFamilyId,LessonId,CommunicationTask,Map Language Material)]
constructionSamples course =
    [(constructionFamily,constructionGate,selected,materials)
    | ConstructionReview{constructionFamily,constructionGate,constructionCases} <- Map.elems (courseReviews course)
    , (selected,materials) <- constructionCases]

sourceGateCues :: ResolvedSource -> LessonId -> Either Text [Language]
sourceGateCues source key = maybe (Left ("Unknown unlock lesson " <> unLessonId key)) (Right . NE.toList . lessonCues)
    (lookup key [(lessonId lesson,lesson) | lesson <- sourceLessons source])
