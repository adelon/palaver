module CourseGolden (tests) where

import Data.Aeson (ToJSON, Value, encode, object, (.=))
import Control.Monad (forM)
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (fold)
import Data.Function (on)
import Data.List (groupBy, sort)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Palaver.Language (Language, languageTag)
import Palaver.Content.Compile (constructionSamples)
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Curriculum (courses)
import Palaver.Content.Example (PreparedExample (..))
import Palaver.Content.Load
import Palaver.Content.Story
import Palaver.Content.Vocabulary
import Palaver.Exercise.Task
import Palaver.GF.Interlinear
import Palaver.Interaction.Types (PreparedPredication (..), Witness (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden

tests :: IO LoadedContent -> TestTree
tests published = testGroup "authored teaching" $
    goldenVsString "published cues" "test/golden/course/catalogue.txt" (do
        content <- published
        pure $ foldMap (\c -> line (unCourseId (courseId c)) (courseCueTags c)) (loadedCourses content))
    : goldenVsString "review and unit-check step references" "test/golden/course/step-references.txt" (do
        references <- forM editions $ \(name, render) -> do
            (_, rows) <- render
            pure (rows, [name])
        pure $ foldMap (\(rows, names) -> line "editions" (sort names) <> rows)
            (Map.toAscList (Map.fromListWith (<>) references)))
    : [goldenVsString (T.unpack name) ("test/golden/course/" <> T.unpack name <> ".txt") (fst <$> render)
      | (name, render) <- editions]
  where
    editions = [(unCourseId (sourceId source) <> "/" <> languageTag cue, renderEdition (sourceId source) cue)
               | source <- courses, cue <- NE.toList (sourceCues source)]
    renderEdition cid language = do
        content <- published
        course <- maybe (fail ("Missing course " <> T.unpack (unCourseId cid))) pure (Map.lookup cid (loadedCourses content))
        edition <- maybe (fail "Missing course edition") pure (courseIn language course)
        either (fail . T.unpack) pure (courseText edition language)

courseText :: CompiledCourse -> Language -> Either Text (BL.ByteString, BL.ByteString)
courseText course cue = do
    (teaching,cards) <- fold <$> traverse unitRows (courseUnits course)
    let cardRow name owner card = case [key | (lid,key,candidate) <- cards, maybe True (== lid) owner, candidate == card] of
            key:_ -> (mempty, line name (object ["step" .= key]))
            [] -> (line name (materialText (cardMaterial card)), mempty)
        vocabulary = foldMap (\item -> line ("word/" <> vocabKey (itemId item))
            (itemStudyForm item, Map.lookup cue (itemReferences item), itemPronunciation item, Map.lookup cue (itemIntent item))) (courseVocabulary course)
        reviews = [cardRow ("review/" <> unReviewFamilyId family <> "/" <> T.pack (show index)) Nothing (CommunicationCard task material)
                  | familyCases <- groupBy ((==) `on` familyOf) (constructionSamples course)
                  , (index,(family,_,task,forms)) <- numbered familyCases, Just material <- [Map.lookup cue forms]]
        checks = [cardRow ("check/" <> unUnitId unit <> "/" <> T.pack (show index) <> "/" <> unLessonId lid)
                    (Just lid) (CommunicationCard (checkTask exercise) material)
                 | (unit,entries) <- Map.toAscList (courseUnitChecks course), (index,exercise) <- numbered entries
                 , let lid = checkLessonId exercise, Just material <- [Map.lookup cue (checkPresentations exercise)]]
    pure $ (line "course" [courseTitle course,courseGoal course] <> teaching <> vocabulary, mempty) <> fold reviews <> fold checks
  where
    familyOf (family,_,_,_) = family
    numbered :: Foldable f => f a -> [(Int,a)]
    numbered = zip [1..] . foldr (:) []
    unitRows unit = case filter (elem cue . lessonCues) (NE.toList (unitLessons unit)) of
        [] -> pure mempty
        visible -> do
            (lessons,cards) <- fold <$> traverse lessonRows visible
            pure (line ("unit/" <> unUnitId (unitId unit)) [unitTitle unit,unitGoal unit] <> lessons,cards)
    lessonRows lesson = do
        (steps,cards) <- fold <$> traverse (stepRow lid) (lessonSteps lesson)
        let notes = [line ("note/" <> unLessonId lid <> "/" <> unStepId step) (helpText entry) | entry <- lessonHelp lesson, step <- helpSteps entry]
            examples = [line ("example/" <> unLessonId lid) (Map.lookup cue forms, Map.lookup (courseTarget course) forms, gloss)
                | PreparedExample forms gloss <- Map.findWithDefault [] lid (courseExamples course)]
        pure (line ("lesson/" <> unLessonId lid) (lessonTitle lesson,map helpText (lessonHelp lesson))
            <> mconcat notes <> mconcat examples <> steps,cards)
      where lid = lessonId lesson
    stepRow lid (sid,step) = case step of
        Introduce item -> pure (line key (object ["introduce" .= vocabKey item]),[])
        Task _ -> do
            prepared <- maybe (Left ("Missing authored task " <> key)) Right (Map.lookup (lid,sid) (courseTasks course))
            task <- realizeTask (courseTarget course) cue previewSeed prepared
            pure (line key (taskText task), [(lid,key,card) | CommunicationData card <- [task]])
      where key = "step/" <> unLessonId lid <> "/" <> unStepId sid

line :: ToJSON a => Text -> a -> BL.ByteString
line key value = BL.fromStrict (T.encodeUtf8 key) <> "\t" <> encode value <> "\n"

materialText :: Material -> Value
materialText material = object
    [ "instruction" .= materialInstruction material, "prompt" .= partText (materialPrompt material)
    , "context" .= map partText (materialContext material), "help" .= materialHelp material
    , "model" .= partText (materialModel material), "explanation" .= maybe "" id (materialModelHelp material)
    , "choices" .= materialChoices material, "feedback" .= feedbackByCode material ]

taskText :: TaskData -> Value
taskText task = case task of
    CommunicationData (CommunicationCard _ m) -> materialText m
    StoryData story -> object ["title" .= storyTitle story, "passages" .=
        [(utteranceTargetText u, utteranceNaturalTranslation u, blankChoices <$> beatBlank beat)
        | beat <- NE.toList (storyPassages story), let u = beatUtterance beat]]
    DescriptionData p -> object ["meaning" .= predicationMeaning p,"sentence" .= predicationSentence p,
        "cue" .= predicationCue p,"models" .= [(witnessCue w,witnessSentence w) | w <- predicationWitnesses p]]
    MeaningData (MeaningCard prompt answers pronunciation) -> object ["prompt" .= prompt,"answers" .= answers,"pronunciation" .= pronunciation]
    MatchData (MatchBoard pairs order) -> object ["pairs" .= pairs,"order" .= order]
    ArticleData (ArticleCard noun choices answer) -> object ["noun" .= noun,"choices" .= choices,"answer" .= answer]
    ProductionData ProductionCard{productionPrompt,productionAnswers} -> object ["prompt" .= productionPrompt,"answers" .= productionAnswers]
    ClozeData (ClozeCard prompt before correct after choices) -> object ["prompt" .= prompt,"sentence" .= [before,correct,after],"choices" .= choices]
    WritingData (WritingCard prompt pinyin character _ position count) -> object ["prompt" .= prompt,"pinyin" .= pinyin,"character" .= character,"position" .= position,"count" .= count]
