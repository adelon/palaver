module Palaver.Learning.Plan (
    CourseAction (..), nextCourseAction, coursePosition, lessonReady, lessonAvailable, guidedPlan,
    lessonCovered, readyUnitCheck, unitCheckPlan,
    ReviewQueue (..), reviewQueue, vocabularyReviews, selectReviews, reviewTask, resolveTask, exerciseContext,
    VocabularyAction (..), nextVocabularyAction, vocabularyItems, nextVocabulary, vocabularyStudyPlan,
    mixedPracticePlan, PracticeAction (..), nextPracticeAction,
) where

import Control.Monad (unless)
import Palaver.Language (Language)
import Data.List (find, nub, sortOn, transpose)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import Palaver.Content.Communication
import Palaver.Content.Course
import Palaver.Content.Vocabulary
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Shuffle (choose, shuffle, splitSeed, withSeeds)
import Palaver.GF.Grammar (profileName)
import Palaver.GF.Types (ConcreteName (..))
import Palaver.Interaction.Types (InteractionContext (..))
import Palaver.Exercise.Task
import Palaver.Learning.Problem
import Palaver.Learning.Types

data CourseAction = StartLesson PublishedLesson | ResumeLesson Run | ResumeCheck Run
    deriving stock (Eq, Show)

nextCourseAction :: [Run] -> (PublishedUnit,PublishedLesson) -> CourseAction
nextCourseAction active (unit,lesson) = case find ((== UnitCheck (unitId unit)) . runKind) active of
    Just run -> ResumeCheck run
    Nothing -> maybe (StartLesson lesson) ResumeLesson (find ((== Guided (lessonId lesson)) . runKind) active)

-- No readiness or cue check needed: Compile ensures that main lessons depend
-- only on earlier main lessons and support every course cue.
coursePosition :: CompiledCourse -> LearnerFacts -> Maybe (PublishedUnit,PublishedLesson)
coursePosition course facts = listToMaybe
    [(unit,lesson) | unit <- NE.toList (courseUnits course),lesson <- NE.toList (unitLessons unit)
        ,lessonTrack lesson == CourseLesson,lessonId lesson `notElem` covered]
  where covered = coveredLessons course facts

coveredLessons :: CompiledCourse -> LearnerFacts -> [LessonId]
coveredLessons course facts = nub (completedLessons facts <>
    [lessonId lesson | unit <- NE.toList (courseUnits course),unitId unit `elem` placedUnits facts
        ,lesson <- NE.toList (unitLessons unit),lessonTrack lesson == CourseLesson])

lessonCovered :: CompiledCourse -> LearnerFacts -> LessonId -> Bool
lessonCovered course facts key = key `elem` coveredLessons course facts

lessonReady :: CompiledCourse -> LearnerFacts -> LessonId -> Bool
lessonReady course facts key = all (lessonCovered course facts)
    (Map.findWithDefault [] key (coursePrerequisites course))

lessonAvailable :: CompiledCourse -> LearnerFacts -> Maybe PublishedLesson -> LessonId -> Bool
lessonAvailable course facts current key = case findLesson course key of
    Nothing -> False
    Just lesson -> lessonReady course facts key && (lessonTrack lesson == ExtraLesson
        || lessonCovered course facts key || Just (lessonId lesson) == fmap lessonId current)

guidedPlan :: CompiledCourse -> Language -> LearnerFacts -> PublishedLesson -> AttemptSeed -> Either Problem [PlanEntry]
guidedPlan course cue facts lesson seed = do
    let lessonKey = lessonId lesson
    unless (cue `elem` lessonCues lesson && lessonReady course facts lessonKey) (Left ActivityConflict)
    let steps = NE.toList (lessonSteps lesson)
        new item = Set.notMember item (introducedItems facts)
        authored = lessonVocabulary lesson
        preparation = [studyWord item | item <- Map.findWithDefault [] lessonKey (courseLessonVocabulary course)
            ,item `notElem` authored,new item]
        activity (sid,Introduce item) = if new item then Just (StudyWord sid item) else Nothing
        activity (sid,Task _) = Just (AuthoredStep sid (taughtPhraseAt lesson sid))
        activities = preparation <> mapMaybe activity steps
    pure (map (uncurry PlanEntry) (withSeeds seed activities))

readyUnitCheck :: CompiledCourse -> Maybe (PublishedUnit,PublishedLesson) -> UnitId -> Maybe (NE.NonEmpty UnitCheckExercise)
readyUnitCheck course position key = case position of
    Just (unit,_) | unitId unit == key -> Map.lookup key (courseUnitChecks course)
    _ -> Nothing

unitCheckPlan :: CompiledCourse -> Language -> LearnerFacts -> UnitId -> AttemptSeed -> Either Problem [PlanEntry]
unitCheckPlan course cue facts key seed = do
    entries <- maybe (Left ActivityConflict) (Right . NE.toList) (readyUnitCheck course (coursePosition course facts) key)
    unless (courseSupportsCue course cue) (Left (BrokenInvariant "Unit check planned in an unsupported cue"))
    let activity index exercise = CheckStep key index (checkLessonId exercise) (checkCreditedVocabulary exercise)
    pure (map (uncurry PlanEntry) (withSeeds seed (zipWith activity [0..] entries)))

vocabularyItems :: CompiledCourse -> [StudyItem]
vocabularyItems course =
    [item | ref <- nub (concatMap wordsFor lessons), Just item <- [Map.lookup ref (courseVocabulary course)]]
  where
    lessons = courseLessons course <> filter ((== ExtraLesson) . lessonTrack) (allLessons course)
    wordsFor lesson = Map.findWithDefault [] (lessonId lesson) (courseLessonVocabulary course) <> lessonVocabulary lesson

nextVocabulary :: CompiledCourse -> LearnerFacts -> [StudyItem]
nextVocabulary course facts = take 3
    [item | ref <- nub (upcoming <> map itemId (vocabularyItems course))
        ,Set.notMember ref (introducedItems facts),Just item <- [Map.lookup ref (courseVocabulary course)]]
  where
    upcoming = concat [Map.findWithDefault [] (lessonId lesson) (courseLessonVocabulary course) <> lessonVocabulary lesson
        | lesson <- courseLessons course,not (lessonCovered course facts (lessonId lesson))]

studyWord :: VocabId -> PlannedActivity
studyWord item = StudyWord (StepId ("study:" <> vocabKey item)) item

vocabularyStudyPlan :: CompiledCourse -> LearnerFacts -> AttemptSeed -> [PlanEntry]
vocabularyStudyPlan course facts seed =
    [PlanEntry (studyWord (itemId item)) entrySeed
        | (item,entrySeed) <- withSeeds seed (nextVocabulary course facts)]

data ReviewQueue = ReviewQueue
    { dueReviews :: [(CardId, NE.NonEmpty ReviewBinding)]
    , firstReviews :: [(CardId, NE.NonEmpty ReviewBinding)]
    } deriving stock (Eq, Show)

data VocabularyAction = ResumeVocabulary Run | ReviewVocabulary | LearnVocabulary | VocabularyCaughtUp
    deriving stock (Eq, Show)
nextVocabularyAction :: CompiledCourse -> LearnerFacts -> [Run] -> ReviewQueue -> VocabularyAction
nextVocabularyAction course facts runs available = case find ((== Vocabulary) . runKind) runs of
    Just run -> ResumeVocabulary run
    Nothing | not (null (dueReviews queue) && null (firstReviews queue)) -> ReviewVocabulary
            | not (null (nextVocabulary course facts)) -> LearnVocabulary
            | otherwise -> VocabularyCaughtUp
  where queue = vocabularyReviews course available

-- Uncapped: the review counts shown to learners and the session planner both
-- use this queue.
reviewQueue :: UTCTime -> CompiledCourse -> Language -> LearnerFacts -> Maybe (Set.Set VocabId) -> Map.Map CardId UTCTime -> ReviewQueue
reviewQueue now course cue facts selection dueTimes =
    ReviewQueue (map snd (sortOn fst due)) [entry | (entry,Nothing) <- cards]
  where
    specs = Map.mapMaybe (NE.nonEmpty . eligible) (Map.filter (elem cue . reviewCuesFor course) (courseReviews course))
    cards = [(entry,Map.lookup card dueTimes) | entry@(card,_) <- Map.toAscList specs]
    due = [(at,entry) | (entry,Just at) <- cards, at <= now]
    introduced = introducedItems facts
    gate = lessonCovered course facts
    word item = Set.member item introduced && maybe True (Set.member item) selection
    eligible spec = case spec of
        MeaningReview item -> [VocabularyBinding (reviewId spec) | word item]
        ArticleReview item lesson _ -> [VocabularyBinding (reviewId spec) | word item && gate lesson]
        HandwritingReview item lesson -> [VocabularyBinding (reviewId spec) | word (writingPhrase item) && gate lesson]
        ConstructionReview{constructionFamily,constructionGate,constructionPhrase,constructionCases} ->
            [ConstructionBinding constructionFamily index
            | maybe (gate constructionGate) word constructionPhrase
            , (index,(selected,_)) <- zip [0..] constructionCases
            , caseEligible introduced (if constructionPhrase == Nothing then selection else Nothing) selected]

vocabularyReviews :: CompiledCourse -> ReviewQueue -> ReviewQueue
vocabularyReviews course queue = ReviewQueue (wordsOnly (dueReviews queue)) (wordsOnly (firstReviews queue))
  where
    wordsOnly = filter (\(card,_) -> case Map.lookup card (courseReviews course) of
        Just MeaningReview{} -> True
        Just ConstructionReview{constructionPhrase=Just _} -> True
        _ -> False)

selectReviews :: ReviewQueue -> AttemptSeed -> [PlanEntry]
selectReviews queue = planReviews (take 10 (dueReviews queue <> take 3 (firstReviews queue)))

planReviews :: [(CardId, NE.NonEmpty ReviewBinding)] -> AttemptSeed -> [PlanEntry]
planReviews entries seed =
    [PlanEntry (RecallCard (choose entrySeed bindings)) entrySeed
    | ((_,bindings),entrySeed) <- withSeeds seed entries]

mixedPracticePlan :: CompiledCourse -> Language -> LearnerFacts -> ReviewQueue -> AttemptSeed -> [PlanEntry]
mixedPracticePlan course cue facts queue seed = take 10 (leading <> exercises <> later)
  where
    (leading,later) = splitAt 6 (planReviews (mixedReviewCandidates queue) recallSeed)
    (recallSeed,practiceSeed) = splitSeed seed
    (lessonSeed,exerciseSeed) = splitSeed practiceSeed
    candidates = concat [shuffle orderSeed steps | (steps,orderSeed) <- withSeeds lessonSeed (practiceLessons course cue facts)]
    formats = [[(lesson,sid) | (lesson,sid,spec) <- candidates, practiceFormat spec == Just format] | format <- [minBound..maxBound]]
    exercises = [PlanEntry (PracticeStep lesson sid) entrySeed
        | ((lesson,sid),entrySeed) <- withSeeds exerciseSeed (take 4 (concat (transpose formats)))]

mixedReviewCandidates :: ReviewQueue -> [(CardId,NE.NonEmpty ReviewBinding)]
mixedReviewCandidates queue = dueReviews queue <> take 3 (concat (transpose groups))
  where
    eligible = firstReviews queue
    groups = [[entry | entry@(MeaningRecall _,_) <- eligible]
             ,[entry | entry@(ConstructionRecall _,_) <- eligible]
             ,[entry | entry@(ArticleRecall _,_) <- eligible]
             ,[entry | entry@(HandwritingRecall _,_) <- eligible]]

data PracticeFormat = Matching | ClozePractice | Translation | Description
    deriving stock (Eq, Enum, Bounded)

practiceFormat :: TaskSpec -> Maybe PracticeFormat
practiceFormat MatchItems{} = Just Matching
practiceFormat Cloze{} = Just ClozePractice
practiceFormat Produce{} = Just Translation
practiceFormat Describe{} = Just Description
practiceFormat _ = Nothing

-- Empty groups retain the seed assigned to each covered lesson, even in a restricted cue.
practiceLessons :: CompiledCourse -> Language -> LearnerFacts -> [[(LessonId,StepId,TaskSpec)]]
practiceLessons course cue facts =
    [[(key,sid,spec) | Just lesson <- [findLesson course key], cue `elem` lessonCuesFor course key
                     , (sid,Task spec) <- NE.toList (lessonSteps lesson)
                     , all (`Set.member` introducedItems facts) (taskDependencies spec)]
    | key <- coveredLessons course facts]

data PracticeAction = ResumePractice Run | StartPractice | LearnForPractice
    deriving stock (Eq, Show)
nextPracticeAction :: CompiledCourse -> Language -> LearnerFacts -> [Run] -> ReviewQueue -> PracticeAction
nextPracticeAction course cue facts runs queue = case find ((== MixedPractice) . runKind) runs of
    Just run -> ResumePractice run
    Nothing | not (null (mixedReviewCandidates queue)) || any (any available) (practiceLessons course cue facts) -> StartPractice
            | otherwise -> LearnForPractice
  where available (_,_,spec) = isJust (practiceFormat spec)

reviewTask :: CompiledCourse -> Language -> AttemptSeed -> ReviewBinding -> Either Text TaskData
reviewTask course cue seed binding = case binding of
    ConstructionBinding family index -> case Map.lookup (ConstructionRecall family) (courseReviews course) of
        Just ConstructionReview{constructionCases} -> do
            (selected,presentations) <- maybe (Left "Frozen construction case is outside its family") Right (lookup index (zip [0..] constructionCases))
            material <- maybe (Left "Missing communication cue") Right (Map.lookup cue presentations)
            pure (CommunicationData (CommunicationCard selected material))
        _ -> Left "Unknown construction family"
    VocabularyBinding card -> case Map.lookup card (courseReviews course) of
        Just (MeaningReview ref) -> do
            item <- lookupItem ref
            prompt <- referenceFor cue item
            answers <- maybe (Left "Missing target references") Right (Map.lookup (courseTarget course) (itemReferences item))
            let intent = maybe "" (" — " <>) (Map.lookup cue (itemIntent item))
            pure (MeaningData (MeaningCard (prompt <> intent) answers (itemPronunciation item)))
        Just (ArticleReview _ _ article) -> realize (PreparedArticle article)
        Just (HandwritingReview item _) -> lookupItem (writingPhrase item) >>= realize . PreparedWriting item
        _ -> Left "Unknown vocabulary review"
  where
    lookupItem ref = maybe (Left "Unknown review item") Right (Map.lookup ref (courseVocabulary course))
    realize = realizeTask (courseTarget course) cue seed

-- Resolve the addressed frozen entry, including historical positions after the cursor advances.
resolveTask :: CompiledCourse -> Run -> PlanEntry -> Either Text TaskData
resolveTask course run entry
    | courseId course /= runCourseId run = Left "Run belongs to another course"
    | otherwise = case (runKind run,entryActivity entry) of
        (Guided lesson,AuthoredStep step _) -> authored lesson step
        (MixedPractice,PracticeStep lesson step) -> authored lesson step
        (kind,RecallCard binding) | allowsRecall kind -> reviewTask course cue (entrySeed entry) binding
        (UnitCheck unit,CheckStep key index lesson _) | key == unit -> do
            exercise <- maybe (Left "Missing check task") Right
                (Map.lookup unit (courseUnitChecks course) >>= lookup index . zip [0..] . NE.toList)
            if checkLessonId exercise /= lesson then Left "Check binding disagrees with its lesson" else pure ()
            material <- maybe (Left "Missing check cue") Right (Map.lookup cue (checkPresentations exercise))
            pure (CommunicationData (CommunicationCard (checkTask exercise) material))
        _ -> Left "Plan entry does not address an exercise in this run"
  where
    cue = runCue run
    authored lesson step = do
        prepared <- maybe (Left ("Missing prepared task: " <> unCourseId (courseId course) <> "/" <> unLessonId lesson <> "/" <> unStepId step)) Right (Map.lookup (lesson,step) (courseTasks course))
        realizeTask (courseTarget course) cue (entrySeed entry) prepared

exerciseContext :: CompiledCourse -> Run -> PlanEntry -> InteractionContext
exerciseContext course run entry = InteractionContext (courseId course) source (courseTarget course) (runCue run) concrete
  where
    source = maybe "practice" fst (entrySourceStep (runKind run) entry)
    concrete = ConcreteName (profileName (courseTargetProfile course))
