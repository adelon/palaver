module Palaver.Content.Course.Internal (
    module Palaver.Content.Localized, module Palaver.Content.Id, lessonSource, lessonNotes, courseCueTags, CourseSource, ResolvedSource, CourseDefinition (..), CueSelection (..), UnitSource, LessonSource, Unit (..), Lesson (..), PublishedUnit, PublishedLesson, CourseEdition (..), courseIn, courseTitle, courseGoal, courseUnits, LessonTrack (..), LessonStep (..), ExampleSpec (..), TaskSpec (..), ExpressionSpec (..), ClozeSpec (..), ProductionOrthography (..),
    ReviewRecipe (..), ReviewFamilyId (..), CardId (..), cardKey, parseCardKey, ReviewSpec (..), reviewId,
    WritingItem (..), CompiledCourse (..),
    UnitCheckExercise (..), unitCheckValue,
    sourceLessons, sourceVocabulary, lessonVocabulary, taughtPhraseAt, courseTargetTag, lessonCuesFor, reviewGate, reviewCuesFor,
    courseSupportsCue,
    allLessons, courseLessons, findLesson,
) where

import Palaver.Content.Localized
import Palaver.Content.Id
import Palaver.Language
import Data.Aeson (Value, object, (.=))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Communication
import Palaver.Content.Communication.Material (Material, materialValue)
import Palaver.Content.Example
import Palaver.Content.Vocabulary
import Palaver.GF.Grammar (Profile)
import Palaver.GF.Resources (GrammarId)

import Palaver.Exercise.Task (TaskSpec (..), ExpressionSpec (..), ClozeSpec (..), ProductionOrthography (..), ArticleCard, PreparedTask)
import Palaver.Types.Slug (isSafeSlug)
import Palaver.Script.Character

data LessonStep = Introduce VocabId | Task TaskSpec
    deriving stock (Eq, Show)
data LessonTrack = CourseLesson | ExtraLesson
    deriving stock (Eq, Show)
data CueSelection = AllCues | OnlyCues (NonEmpty Language) | ExceptCues (NonEmpty Language)
    deriving stock (Eq, Show)

type LessonSource = Lesson CueSelection Localized
type PublishedLesson = Lesson (NonEmpty Language) Text

data Lesson availability copy = LessonSource
    { lessonId :: !LessonId, lessonTitle :: !copy
    , lessonSteps :: !(NonEmpty (StepId, LessonStep))
    , lessonCues :: !availability
    , lessonExamples :: ![ExampleSpec]
    , lessonHelp :: ![HelpEntry copy], lessonSkills :: ![Text]
    , lessonTrack :: !LessonTrack
    , lessonPhraseIntroductions :: ![(StepId, VocabId, ReviewFamilyId)]
    , lessonRequires :: ![Text]
    } deriving stock (Eq, Show)

lessonSource :: LessonTrack -> LessonId -> Localized -> NonEmpty (StepId,LessonStep) -> LessonSource
lessonSource track key title steps = LessonSource
    { lessonId = key, lessonTitle = title, lessonTrack = track, lessonSteps = steps
    , lessonCues = AllCues, lessonExamples = [], lessonHelp = [], lessonSkills = []
    , lessonPhraseIntroductions = [], lessonRequires = []
    }

type UnitSource = Unit LessonSource Localized
type PublishedUnit = Unit PublishedLesson Text

data Unit lesson copy = UnitSource
    { unitId :: !UnitId, unitTitle :: !copy, unitGoal :: !copy
    , unitLessons :: !(NonEmpty lesson)
    } deriving stock (Eq, Show)
data ReviewRecipe = ArticleRecipe [VocabId] LessonId [Text] | WritingRecipe [VocabId] LessonId [Text]
    | ConstructionRecipe ReviewFamilyId CaseRecipe LessonId
    deriving stock (Eq, Show)
type CourseSource = CourseDefinition CueSelection
type ResolvedSource = CourseDefinition (NonEmpty Language)

data CourseDefinition cues = CourseSource
    { sourceId :: !CourseId, sourceTarget :: !Language, sourceDefaultCue :: !Language
    , sourceCues :: !(NonEmpty Language), sourceUnits :: !(NonEmpty (Unit (Lesson cues Localized) Localized))
    , sourcePools :: ![(Text, NonEmpty VocabId)]
    , sourceNamedItems :: ![(Text, (GrammarId, Text))]
    , sourceTitle :: !Localized, sourceGoal :: !Localized
    , sourceIntents :: ![(VocabId, Localized)]
    , sourceReviewRecipes :: ![ReviewRecipe]
    , sourceGrammar :: !GrammarId
    , sourceUnitChecks :: ![(UnitId, NonEmpty (LessonId, CommunicationTask))]
    } deriving stock (Eq, Show)

newtype ReviewFamilyId = ReviewFamilyId {unReviewFamilyId :: Text}
    deriving stock (Eq, Ord, Show)
data CardId = MeaningRecall VocabId | ArticleRecall VocabId | HandwritingRecall ScriptCharacterRef | ConstructionRecall ReviewFamilyId
    deriving stock (Eq, Ord, Show)
cardKey :: CardId -> Text
cardKey (ConstructionRecall family) = "construction:" <> unReviewFamilyId family
cardKey (MeaningRecall item) = "meaning:" <> vocabKey item
cardKey (ArticleRecall item) = "gender:" <> vocabKey item
cardKey (HandwritingRecall ref) = "writing:" <> unScriptCharacterRef ref
parseCardKey :: Text -> Either Text CardId
parseCardKey key
    | Just value <- T.stripPrefix "meaning:" key = MeaningRecall <$> parseVocabKey value
    | Just value <- T.stripPrefix "gender:" key = ArticleRecall <$> parseVocabKey value
    | Just value <- T.stripPrefix "writing:" key, Just ref <- parseCharacterRef value = Right (HandwritingRecall ref)
    | Just value <- T.stripPrefix "construction:" key, isSafeSlug value = Right (ConstructionRecall (ReviewFamilyId value))
    | otherwise = Left "Invalid review identity"

data ReviewSpec = MeaningReview VocabId | ArticleReview VocabId LessonId ArticleCard | HandwritingReview WritingItem LessonId
    | ConstructionReview
        { constructionFamily :: ReviewFamilyId
        , constructionRecipe :: CaseRecipe
        , constructionGate :: LessonId
        , constructionPhrase :: Maybe VocabId
        , constructionCases :: [(CommunicationTask, Map Language Material)]
        }
    deriving stock (Eq, Show)
reviewId :: ReviewSpec -> CardId
reviewId ConstructionReview{constructionFamily} = ConstructionRecall constructionFamily
reviewId (MeaningReview item) = MeaningRecall item
reviewId (ArticleReview item _ _) = ArticleRecall item
reviewId (HandwritingReview item _) = HandwritingRecall (writingRef item)

data UnitCheckExercise = UnitCheckExercise
    { checkLessonId :: !LessonId, checkTask :: !CommunicationTask
    , checkCreditedVocabulary :: ![VocabId], checkPresentations :: !(Map Language Material)
    } deriving stock (Eq, Show)

unitCheckValue :: UnitCheckExercise -> Value
unitCheckValue exercise = object
    ["lesson" .= checkLessonId exercise,"task" .= communicationValue (checkTask exercise)
    ,"presentations" .= Map.map materialValue (checkPresentations exercise)]

data CompiledCourse = CompiledCourse
    { courseId :: !CourseId, courseTarget :: !Language, courseDefaultCue :: !Language
    , courseEdition :: !CourseEdition, courseEditions :: !(Map Language CourseEdition)
    , courseVocabulary :: !(Map VocabId StudyItem)
    , courseReviews :: !(Map CardId ReviewSpec)
    , courseCues :: !(NonEmpty Language)
    , courseTargetProfile :: !Profile
    , courseTasks :: !(Map (LessonId, StepId) PreparedTask)
    , coursePools :: !(Map Text (NonEmpty VocabId))
    , courseWarnings :: ![Text]
    , courseGrammar :: !GrammarId
    , coursePrerequisites :: !(Map LessonId [LessonId])
    , courseLessonVocabulary :: !(Map LessonId [VocabId])
    , courseExamples :: !(Map LessonId [PreparedExample])
    , courseUnitChecks :: !(Map UnitId (NonEmpty UnitCheckExercise))
    }

data CourseEdition = CourseEdition
    { editionTitle :: !Text, editionGoal :: !Text, editionUnits :: !(NonEmpty PublishedUnit)
    , editionLessons :: !(Map LessonId PublishedLesson) }

courseIn :: Language -> CompiledCourse -> Maybe CompiledCourse
courseIn cue course = (\edition -> course{courseEdition=edition}) <$> Map.lookup cue (courseEditions course)

courseTitle, courseGoal :: CompiledCourse -> Text
courseTitle = editionTitle . courseEdition
courseGoal = editionGoal . courseEdition

courseUnits :: CompiledCourse -> NonEmpty PublishedUnit
courseUnits = editionUnits . courseEdition

courseTargetTag :: CompiledCourse -> Text
courseTargetTag = languageTag . courseTarget

lessonCuesFor :: CompiledCourse -> LessonId -> [Language]
lessonCuesFor course key = maybe [] (NE.toList . lessonCues) (findLesson course key)
reviewGate :: ReviewSpec -> Maybe LessonId
reviewGate MeaningReview{} = Nothing
reviewGate (ArticleReview _ gate _) = Just gate
reviewGate (HandwritingReview _ gate) = Just gate
reviewGate ConstructionReview{constructionGate} = Just constructionGate
reviewCuesFor :: CompiledCourse -> ReviewSpec -> [Language]
reviewCuesFor course spec = maybe (NE.toList (courseCues course)) (lessonCuesFor course) (reviewGate spec)

courseCueTags :: CompiledCourse -> [Text]
courseCueTags = map languageTag . NE.toList . courseCues

courseSupportsCue :: CompiledCourse -> Language -> Bool
courseSupportsCue course cue = cue `elem` courseCues course

lessonNotes :: Lesson availability copy -> [(StepId,Text)]
lessonNotes lesson = [(step,helpId entry) | entry <- lessonHelp lesson, step <- helpSteps entry]

allLessons :: CompiledCourse -> [PublishedLesson]
allLessons = concatMap (NE.toList . unitLessons) . NE.toList . courseUnits
courseLessons :: CompiledCourse -> [PublishedLesson]
courseLessons = filter ((== CourseLesson) . lessonTrack) . allLessons
findLesson :: CompiledCourse -> LessonId -> Maybe PublishedLesson
findLesson course key = Map.lookup key (editionLessons (courseEdition course))
lessonVocabulary :: Lesson availability copy -> [VocabId]
lessonVocabulary lesson = mapMaybe introduced (NE.toList (lessonSteps lesson))
  where
    introduced (_,Introduce item) = Just item
    introduced (step,Task _) = taughtPhraseAt lesson step

taughtPhraseAt :: Lesson availability copy -> StepId -> Maybe VocabId
taughtPhraseAt lesson step = lookup step [(sid,item) | (sid,item,_) <- lessonPhraseIntroductions lesson]

sourceLessons :: CourseDefinition cues -> [Lesson cues Localized]
sourceLessons = concatMap (NE.toList . unitLessons) . NE.toList . sourceUnits
sourceVocabulary :: CourseDefinition cues -> Set VocabId
sourceVocabulary = Set.fromList . concatMap lessonVocabulary . sourceLessons
