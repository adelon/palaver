module LearningUX (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.HUnit ((@?=))
import TestSupport (left, right, submitAttempt)
import Control.Exception (bracket)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isJust)
import Data.List (find, nub, sort)
import Data.Set qualified as Set
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time (getCurrentTime, UTCTime (..), fromGregorian, addUTCTime)
import Database.SQLite.Simple qualified as SQL
import FSRS.Types (Rating (Good))
import Palaver.Content.Compile (compileCourse)
import Palaver.Copy (uiText, UiMessage (UiReloadPage, UiChangeLanguage))
import Palaver.Content.Course
import Palaver.Content.Curriculum (courses)
import Palaver.Content.Communication (CommunicationTask (EverydayTask, PhraseTask, ResponseTask))
import Palaver.Content.Communication.Response (ResponseObjective (ContextualReply), ReplyPolarity (Affirmative))
import Palaver.Content.Communication.Everyday.Case
    (EverydayCase (ExpressPreference, AskAvailability, ReplyAvailability, RequestBill, RequestQuantity), Availability (Available), DrinkPreference (DoesNotLike),
     Drink (Tea, Coffee), Quantity (Three), ShopItem (Apple))
import Palaver.Content.Communication.Material (Assessment (..), outcomeClass, Classification (Achieved, Conflicting), materialAssessment, materialModel, materialContext, materialAnswers, partText)
import Palaver.Content.Load
import Palaver.Content.Vocabulary (VocabId (NamedItem), presentedItem, itemId, itemStudyForm, lexical, vocabKey)
import Palaver.Db.Connection
import Palaver.Db.Session
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Live (isDisclosed, readChoiceState)
import Palaver.Exercise.Task
import Palaver.Exercise.Match (MatchSide (..))
import Palaver.GF.Resources (GrammarId (EverydayGrammar))
import Palaver.Language (Language (..), languages, languageTag, parseLanguage)
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Problem
import Palaver.Learning.Plan (resolveTask, CourseAction (..), nextCourseAction, coursePosition, lessonReady, lessonAvailable,
    ReviewQueue (..), reviewQueue, vocabularyReviews, selectReviews, mixedPracticePlan, guidedPlan, nextVocabulary, readyUnitCheck)
import Palaver.Learning.Store qualified as Store
import Palaver.Learning.Task
import Palaver.Types (AttemptId (..), LearnerId (..))
import Palaver.Learning.Types
import Palaver.Speech.Service (disabledSpeechService)
import Palaver.Web.Learning.App (mkApp)
import Network.HTTP.Types
import Network.Wai (requestHeaders, requestMethod)
import Network.Wai.Test

memoryRows :: Service.Learning -> LearnerId -> CourseId -> IO (Map.Map Text Text)
memoryRows learning learner cid = Service.withStore learning $ \conn ->
    Map.fromList <$> SQL.query conn "SELECT card,schedule FROM review_schedules WHERE learner_id=? AND course=?" (learner,cid)

dueTimes :: Service.Learning -> LearnerId -> CourseId -> IO (Map.Map CardId UTCTime)
dueTimes learning learner cid = Service.withStore learning (\conn -> Store.loadReviewDueTimes conn learner cid) >>= right

tests :: IO LoadedContent -> TestTree
tests published = testGroup "learning"
    [ testCase "sessions" (published >>= checkSessions)
    , testCase "vocabulary" (published >>= checkVocabulary)
    , testCase "review scopes" (published >>= checkReviewScopes)
    , testCase "lesson vocabulary" (published >>= checkLessonVocabulary)
    , testCase "grammar teaching" (published >>= checkGrammarTeaching)
    , testCase "placement" (published >>= checkPlacement)
    , testCase "advancement" (published >>= checkAdvancement)
    , testCase "fixed expressions" (published >>= checkFixedExpressions)
    , testCase "mixed practice" (published >>= checkMixedPractice)
    , testCase "course position" (published >>= checkCoursePosition)
    , testCase "http flow" (published >>= checkHttpFlow)
    ]

checkCoursePosition :: LoadedContent -> IO ()
checkCoursePosition content =
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        let emptyFacts = LearnerFacts Set.empty [] []
            position done = (lessonId . snd) <$> coursePosition course emptyFacts{completedLessons=done}
            core = map lessonId (courseLessons course)
            extras = [lessonId lesson | lesson <- allLessons course,lessonTrack lesson == ExtraLesson]
            firstUnit = unitId (NE.head (courseUnits course))
            withoutOpeningCheck = course{courseUnitChecks=Map.delete firstUnit (courseUnitChecks course)}
            gap = emptyFacts{completedLessons=take 1 (drop 1 core)}
            current = coursePosition withoutOpeningCheck gap
        assertEqual "An earlier gap in a unit without a check never unlocks a later check: position" (position []) (lessonId . snd <$> current)
        assertEqual "An earlier gap in a unit without a check never unlocks a later check: unit checks"
            (Nothing <$ courseUnits course) (fmap (\unit -> readyUnitCheck withoutOpeningCheck current (unitId unit)) (courseUnits course))
        assertEqual "Optional activities stay outside the main sequence" [] (filter (`elem` core) extras)
        assertEqual "Optional activities do not advance the main course" (position []) (position extras)
        assertEqual "The main course can finish without completing optional activities" Nothing (position core)
        forM_ (zip [0..] core) $ \(index,key) -> do
            let facts = emptyFacts{completedLessons=take index core}
            assertEqual "Every recommended lesson is available after its predecessors: position" (Just key) (position (completedLessons facts))
            assertBool "Every recommended lesson is available after its predecessors: ready" (lessonReady course facts key)
            let available = lessonAvailable course facts (snd <$> coursePosition course facts)
            assertEqual "Course entry allows the next lesson and replays, with later lessons reached through unit checks: unavailable earlier lessons"
                [] (filter (not . available) (take (index + 1) core))
            assertEqual "Course entry allows the next lesson and replays, with later lessons reached through unit checks: available later lessons"
                [] (filter available (drop (index + 1) core))
            assertEqual "Cue changes cannot hide a main lesson" [] (filter (`notElem` lessonCuesFor course key) (NE.toList (courseCues course)))

checkHttpFlow :: LoadedContent -> IO ()
checkHttpFlow content =
    bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
        let learning = Service.Learning "fixture-build" db content
            cue = English
            cid = "a1-sv"
        withAppDb db $ \conn -> do
            right =<< Store.initialize conn "fixture-build"
            SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
            insertSession conn "now" (StoredSession "ux-session" (CsrfToken "ux-csrf") "learner")
        let requestWith language cookieSuffix extraHeaders method endpoint fields = runSession (srequest (SRequest
                (setPath defaultRequest{requestMethod=method,requestHeaders=
                    [(hCookie,"palaver_session=ux-session" <> maybe "" (("; palaver_learner_language=" <>) . T.encodeUtf8) language <> cookieSuffix)
                    ,(hContentType,"application/x-www-form-urlencoded")] <> extraHeaders}
                    (T.encodeUtf8 endpoint))
                (BL.fromStrict (renderSimpleQuery False [(T.encodeUtf8 key,T.encodeUtf8 value) | (key,value) <- fields]))))
                (mkApp disabledSpeechService learning)
            httpWithLanguage language = requestWith language "" []
            http = httpWithLanguage Nothing
            expect status response = simpleStatus response @?= status
            expectRedirect location response = do
                simpleStatus response @?= status303
                lookup hLocation (simpleHeaders response) @?= Just location
        http methodGet "/missing-page" [] >>= expect status404
        http methodPost "/preferences" [("csrf","ux-csrf")] >>= expect status400
        http methodPost "/preferences" [("csrf","wrong"),("language",languageTag cue)] >>= expect status403
        let collisions = requestWith Nothing "; csrf=from-cookie; language=fr" []
        changed <- collisions methodPost "/preferences?csrf=from-query&language=de" [("csrf","ux-csrf"),("language","sv")]
        expectRedirect "/" changed
        let cookies = sort [value | (name,value) <- simpleHeaders changed, name == "Set-Cookie"]
            attrs = "; Path=/; Max-Age=31536000; HttpOnly; SameSite=Lax"
        cookies @?= ["palaver_learner_language=sv" <> attrs, "palaver_session=ux-session" <> attrs]
        assertEqual "Private response cache headers: Vary" (Just "Cookie, HX-Request") (lookup "Vary" (simpleHeaders changed))
        assertEqual "Private response cache headers: Cache-Control" (Just "no-store, private") (lookup "Cache-Control" (simpleHeaders changed))
        collisions methodPost "/preferences?csrf=ux-csrf" [("language","sv")] >>= expect status400
        collisions methodPost "/preferences?language=de" [("csrf","ux-csrf")] >>= expect status400
        collisions methodPost "/preferences" [("csrf","ux-csrf"),("language","sv"),("language","de")] >>= expect status400
        http methodPost ("/courses/" <> unCourseId cid <> "/lessons/everyday-replies/start") [("csrf","ux-csrf")] >>= expect status409
        http methodPost "/courses/a1-sv/lessons/retired-lesson/start" [("csrf","ux-csrf")] >>= expect status404
        specialistListing <- httpWithLanguage (Just "fi") methodGet ("/courses/" <> unCourseId cid) []
        let listing = T.decodeUtf8 (BL.toStrict (simpleBody specialistListing))
        assertBool "Other lesson languages link to the learner-language selector: link" ("href=\"/#cue-language\"" `T.isInfixOf` listing)
        assertBool "Other lesson languages link to the learner-language selector: label" (uiText Finnish UiChangeLanguage `T.isInfixOf` listing)
        run <- right =<< startRequired learning "learner" cid (Just cue) (Guided "things-one")
        forM_ ([(Nothing,"en"),(Just "unknown","en")] <> [(Just code,code) | (code,_) <- languages]) $ \(language,selected) -> do
            home <- httpWithLanguage language methodGet "/" []
            expect status200 home
            let body = T.decodeUtf8 (BL.toStrict (simpleBody home))
            assertBool "The catalog uses the selected instruction language" (("<html lang=\"" <> selected <> "\"") `T.isInfixOf` body)
            forM_ (Map.elems (loadedCourses content)) $ \course -> do
                let link = "href=\"/courses/" <> unCourseId (courseId course) <> "\""
                assertEqual (T.unpack ("Course list for " <> selected <> " shows only courses taught in that language: " <> unCourseId (courseId course)))
                    (courseTargetTag course /= selected && maybe False (courseSupportsCue course) (parseLanguage selected)) (link `T.isInfixOf` body)
            assertEqual "A started course reappears in the active group when its instruction language is selected again"
                (selected /= "sv") ("id=\"active-courses\"" `T.isInfixOf` body)
        http methodGet "/courses/a1-en" [] >>= expectRedirect "/"
        httpWithLanguage (Just "sv") methodPost ("/courses/" <> unCourseId cid <> "/lessons/things-one/start") [("csrf","ux-csrf")]
            >>= expectRedirect "/"
        httpWithLanguage (Just "fi") methodGet "/courses/a1-de/reference/things-one" [] >>= expectRedirect "/courses/a1-de/reference"
        _ <- http methodGet ("/runs/" <> unRunId (runId run)) []
        facts <- Service.withStore learning (\conn -> Store.loadFacts conn "learner" cid) >>= right
        memory <- memoryRows learning "learner" cid
        assertEqual "Loading a run does not grant learning credit: vocabulary" Set.empty (introducedItems facts)
        assertEqual "Loading a run does not grant learning credit: lessons" [] (completedLessons facts)
        assertEqual "Loading a run does not grant learning credit: memory" Map.empty memory
        _ <- Service.withStore learning (\conn -> Store.abandonRun "fixture-build" conn "learner" (runId run))

        -- Start single-step runs directly, so the HTTP tests below needn't
        -- go through each lesson's earlier steps.
        let createWith activeLearning suffix selectedCourse lessonKey stepId = do
                prepared <- right (maybe (Left stepId) Right (Map.lookup (lessonKey,stepId) (courseTasks selectedCourse)))
                task <- right (realizeTask (courseTarget selectedCourse) cue (AttemptSeed 17) prepared)
                Service.withStore activeLearning $ \conn -> do
                    fixtureRun <- right =<< Store.startRun "fixture-build" conn "learner" (RunId suffix) (courseId selectedCourse) (Guided lessonKey) cue [PlanEntry (AuthoredStep stepId Nothing) (AttemptSeed 17)]
                    saved <- right =<< Store.createAttempt "fixture-build" (Service.resolveEntry activeLearning) conn "learner" (AttemptId suffix) (RunId suffix) 0
                    entry <- maybe (fail "Missing frozen fixture step") pure (entryAt fixtureRun 0)
                    assertEqual "Frozen resolver reproduces the prepared exercise: resolved" (Right task) (resolveTask selectedCourse fixtureRun entry)
                    assertEqual "Frozen resolver reproduces the prepared exercise: saved" task (attemptData saved)
                    pure saved
            create = createWith learning
            course key = right (maybe (Left key) Right (Map.lookup key (loadedCourses content)))
        phrases <- course cid
        let phraseStep mode = case [step | ((lid,step),PreparedCommunication _ presentations) <- Map.toList (courseTasks phrases)
                ,lid == "cafe-orders",Just material <- [Map.lookup cue presentations],materialAssessment material == mode] of
                step:_ -> pure step
                [] -> fail "Missing café study or recall"
        studyStep <- phraseStep Study
        study <- create "cafe-study" phrases "cafe-orders" studyStep
        let studyUrl = "/attempts/" <> unAttemptId (attemptId study)
        studied <- http methodPost (studyUrl <> "/submit") [("csrf","ux-csrf"),("completion","study")]
        assertEqual "Study continues directly without a second acknowledgement screen: status" status303 (simpleStatus studied)
        assertEqual "Study continues directly without a second acknowledgement screen: location" (Just "/runs/cafe-study") (lookup hLocation (simpleHeaders studied))
        recallStep <- phraseStep TypedRecall
        recall <- create "cafe-recall" phrases "cafe-orders" recallStep
        let recallUrl = "/attempts/" <> unAttemptId (attemptId recall)
        let invalidForm = [("csrf","ux-csrf"),("completion","bad-mode")]
        recoverable <- requestWith (Just "fr") "" [("HX-Request","true")] methodPost (recallUrl <> "/submit") invalidForm
        expect status400 recoverable
        let fragmentBody = T.decodeUtf8 (BL.toStrict (simpleBody recoverable))
        assertEqual "Recoverable request uses the exercise language and returns its actionable panel: header" (Just "true") (lookup "X-Palaver-Htmx-Error" (simpleHeaders recoverable))
        assertBool "Recoverable request uses the exercise language and returns its actionable panel: exercise" ("id=\"exercise\"" `T.isInfixOf` fragmentBody)
        assertBool "Recoverable request uses the exercise language and returns its actionable panel: alert" ("role=\"alert\"" `T.isInfixOf` fragmentBody)
        assertBool "Recoverable request uses the exercise language and returns its actionable panel: reload" (uiText English UiReloadPage `T.isInfixOf` fragmentBody)
        assertBool "Recoverable request uses the exercise language and returns its actionable panel: fragment" (not ("<html" `T.isInfixOf` fragmentBody))
        ordinary <- httpWithLanguage (Just "fr") methodPost (recallUrl <> "/submit") invalidForm
        expect status400 ordinary
        assertEqual "Ordinary error page can resume the same activity: header" Nothing (lookup "X-Palaver-Htmx-Error" (simpleHeaders ordinary))
        assertBool "Ordinary error page can resume the same activity: page" ("<html lang=\"en\"" `T.isInfixOf` T.decodeUtf8 (BL.toStrict (simpleBody ordinary)))
        assertBool "Ordinary error page can resume the same activity: link" (T.encodeUtf8 recallUrl `BS.isInfixOf` BL.toStrict (simpleBody ordinary))
        _ <- http methodPost (recallUrl <> "/submit") [("csrf","ux-csrf"),("completion","study")]
        (_,_,outstanding) <- right =<< Service.getAttempt learning "learner" (attemptId recall)
        assertEqual "Forging a study acknowledgement cannot skip guided recall" Nothing (attemptResult outstanding)
        _ <- http methodPost (recallUrl <> "/reveal") [("csrf","ux-csrf")]
        helped <- http methodPost (recallUrl <> "/submit") [("csrf","ux-csrf"),("completion","assisted")]
        assertEqual "Assisted completion advances directly after showing the answer: status" status303 (simpleStatus helped)
        assertEqual "Assisted completion advances directly after showing the answer: location" (Just "/runs/cafe-recall") (lookup hLocation (simpleHeaders helped))
        (_,_,completedRecall) <- right =<< Service.getAttempt learning "learner" (attemptId recall)
        assertEqual "The HTTP completion records help explicitly" (Just AssistedPractice) (fmap resultEvidence (attemptResult completedRecall))
        let teachWater lesson
                | lessonId lesson == "cafe-orders" = lesson
                    {lessonSteps = lessonSteps lesson <> NE.singleton ("produce-water",Task (Produce (Word (NamedItem "water")) StrictOrthography))}
                | otherwise = lesson
        source <- right (maybe (Left cid) Right (find ((== cid) . sourceId) courses))
        let waterCourse = source{sourceUnits = fmap (\unit -> unit{unitLessons = fmap teachWater (unitLessons unit)}) (sourceUnits source)}
        compiledWater <- right =<< compileCourse (loadedRegistry content) waterCourse
        let waterLearning = Service.Learning "fixture-build" db content{loadedCourses=Map.insert cid compiledWater (loadedCourses content)}
        water <- createWith waterLearning "cafe-water" compiledWater "cafe-orders" "produce-water"
        (_,_,reopenedWater) <- right =<< Service.getAttempt waterLearning "learner" (attemptId water)
        case attemptData reopenedWater of
            ProductionData ProductionCard{productionGrammar=EverydayGrammar,productionAnswers=model:_} -> do
                graded <- right =<< submitAttempt waterLearning "learner" (attemptId reopenedWater) (Answer model)
                assertEqual "A reopened production task grades its model in the item's grammar" (Just GuidedPractice) (fmap resultEvidence (attemptResult graded))
            _ -> fail "Expected café production with its owning grammar and model"
        nouns <- course cid
        let articleSteps = [step | ((lid,step),PreparedArticle{}) <- Map.toList (courseTasks nouns),lid == "things-one"]
        step <- case articleSteps of x:_ -> pure x; [] -> fail "Missing article task"
        attempt <- create "article" nouns "things-one" step
        (wrong,correct) <- case attemptData attempt of
            ArticleData (ArticleCard _ choices answer) -> case filter (/= answer) choices of x:_ -> pure (x,answer); [] -> fail "Missing article contrast"
            _ -> fail "Expected article task"
        let url = "/attempts/" <> unAttemptId (attemptId attempt)
        _ <- http methodPost (url <> "/submit") [("csrf","ux-csrf"),("answer",wrong)]
        retry <- http methodGet url []
        expect status200 retry
        saved <- right =<< Service.getAttempt learning "learner" (attemptId attempt)
        let (_,_,pending) = saved
        assertEqual "Wrong guided article remains pending and survives reload: result" Nothing (attemptResult pending)
        assertEqual "Wrong guided article remains pending and survives reload: choice" (Right (Just wrong)) (readChoiceState [wrong,correct] (attemptState pending))
        _ <- http methodPost (url <> "/submit") [("csrf","ux-csrf"),("answer",correct)]
        completed <- right =<< Service.getAttempt learning "learner" (attemptId attempt)
        assertEqual "Guided article correction completes without a rating" (Just GuidedPractice) (case completed of (_,_,a) -> fmap resultEvidence (attemptResult a))

        withAppDb db $ \conn -> do
            [SQL.Only count] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
            assertEqual "Guided study and retries create no review events" 0 count

        withAppDb db $ \conn -> SQL.execute_ conn "INSERT INTO review_schedules VALUES ('learner','a1-sv','meaning:lexical:fox_N','invalid')"
        http methodGet "/courses/a1-sv/practice" [] >>= expect status500
        http methodGet "/" [] >>= expect status200
        _ <- right =<< startRequired learning "learner" cid (Just cue) (Guided "first-contact")

        mandarin <- course "mandarin-writing"
        ((lesson,sid),character) <- case [(key,item) | (key,PreparedWriting item _) <- Map.toList (courseTasks mandarin)] of
            first:_ -> pure first
            [] -> fail "Missing guided handwriting"
        guided <- create "guided-writing" mandarin lesson sid
        let card = HandwritingRecall (writingRef character)
            plan = [PlanEntry (RecallCard (VocabularyBinding card)) (AttemptSeed 17)]
        review <- Service.withStore learning (\conn -> Store.startRun "fixture-build" conn "learner" (RunId "review-writing")
            (courseId mandarin) MixedPractice cue plan) >>= right
        (_,_,view) <- right =<< Service.loadRun learning "learner" (runId review)
        rated <- case view of Service.Exercise a -> pure a; _ -> fail "Missing writing review"
        forM_ [(guided,"authored-continue","true",[]),(rated,"learner-rating","false",[("rating","good")])] $
            \(writing,mode,outline,rating) -> do
                let endpoint = "/attempts/" <> unAttemptId (attemptId writing)
                    fields = [("csrf","ux-csrf"),("outcome","quiz-completed"),("totalMistakes","2"),("completion",mode)]
                    loadPage = do
                        page <- http methodGet endpoint []
                        expect status200 page
                        pure (T.decodeUtf8 (BL.toStrict (simpleBody page)))
                active <- loadPage
                assertBool "Writing controls follow the addressed activity: outline" (("data-script-authored=\"" <> outline <> "\"") `T.isInfixOf` active)
                assertBool "Writing controls follow the addressed activity: completion" (("value=\"" <> mode <> "\"") `T.isInfixOf` active)
                assertEqual "Writing controls follow the addressed activity: rating" (not (null rating)) ("name=\"rating\"" `T.isInfixOf` active)
                unless (null rating) $ http methodPost (endpoint <> "/submit") fields >>= expect status400
                let submit = http methodPost (endpoint <> "/submit") (fields <> rating) >>= expect status303
                submit
                receipt <- loadPage
                submit
                retried <- loadPage
                assertEqual "Reload and retry preserve the completed writing result: retry" receipt retried
                assertBool "Reload and retry preserve the completed writing result: completion" (("data-script-completion=\"" <> mode <> "\"") `T.isInfixOf` receipt)
                assertBool "Reload and retry preserve the completed writing result: mistakes" ("data-script-mistakes=\"2\"" `T.isInfixOf` receipt)

checkVocabulary :: LoadedContent -> IO ()
checkVocabulary content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        load = Service.loadRun learning "learner"
        start cid cue kind = startRequired learning "learner" cid (Just cue) kind >>= right
        facts cid = store (\conn -> Store.loadFacts conn "learner" cid) >>= right
        acknowledge run = case drop (runCursor run) (runPlan run) of
            entry:_ -> Service.acknowledge learning "learner" (runId run) (runCursor run) (entryStep entry) >>= right
            [] -> fail "Missing vocabulary step"
    store $ \conn -> do
        right =<< Store.initialize conn "fixture-build"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        let cid = courseId course
            cue = courseDefaultCue course
        study <- start cid cue Vocabulary
        assertBool "A fresh Vocabulary session studies a bounded batch without requiring a course lesson: nonempty" (not (null (runPlan study)))
        assertBool "A fresh Vocabulary session studies a bounded batch without requiring a course lesson: study steps"
            (all (\entry -> case entryActivity entry of StudyWord{} -> True; _ -> False) (runPlan study))
        (_,_,view) <- load (runId study) >>= right
        case view of Service.Introduction{} -> pure (); other -> assertFailure ("Vocabulary reuses the study presentation, got " <> show other)
        first <- acknowledge study
        again <- acknowledge study
        assertEqual "A repeated vocabulary acknowledgement does not consume another word" again first
        case runPlan study of
            entry:_ -> do
                wrong <- Service.acknowledge learning "learner" (runId study) 1 (entryStep entry)
                void (left wrong) -- A mismatched vocabulary step cannot enroll another item
            [] -> fail "Empty vocabulary plan"
        done <- foldM (\current _ -> acknowledge current) first (drop 1 (runPlan study))
        introduced <- facts cid
        memory <- memoryRows learning "learner" cid
        assertEqual "Vocabulary study enrolls words without inventing lesson completion or successful recall: status" Completed (runStatus done)
        assertEqual "Vocabulary study enrolls words without inventing lesson completion or successful recall: vocabulary" (length (runPlan study)) (length (introducedItems introduced))
        assertEqual "Vocabulary study enrolls words without inventing lesson completion or successful recall: lessons" [] (completedLessons introduced)
        assertEqual "Vocabulary study enrolls words without inventing lesson completion or successful recall: memory" Map.empty memory
        lesson <- start cid cue (Guided "first-contact")
        (_,_,savedLesson) <- load (runId lesson) >>= right
        review <- start cid cue Vocabulary
        parallelReview <- start cid cue MixedPractice
        assertBool "Vocabulary reviews assess the same meaning cards, independently of construction and writing review"
            (all (\entry -> case entryCard entry of Just MeaningRecall{} -> True; _ -> False) (runPlan review))
        resumed <- start cid (if cue == English then French else English) Vocabulary
        assertEqual "Vocabulary resume keeps its original cue and chosen reviews" review resumed
        forM_ (runPlan review) $ \_ -> do
            (_,_,reviewView) <- load (runId review) >>= right
            attempt <- case reviewView of Service.Exercise value -> pure value; _ -> fail "Missing vocabulary review"
            _ <- Service.reveal learning "learner" (attemptId attempt) >>= right
            rated <- submitAttempt learning "learner" (attemptId attempt) (SelfRate Good) >>= right
            duplicate <- submitAttempt learning "learner" (attemptId attempt) (SelfRate Good) >>= right
            assertEqual "Repeated review submission retains one assessment" duplicate rated
        reviewed <- facts cid
        times <- dueTimes learning "learner" cid
        assertEqual "Vocabulary review updates the existing shared memory records" 3 (Map.size times)
        now <- getCurrentTime
        let queue = reviewQueue now course cue reviewed Nothing times
        assertEqual "The same word cannot remain a new review in the course mode: due" [] (dueReviews queue)
        assertEqual "The same word cannot remain a new review in the course mode: first" [] (firstReviews queue)
        (_,_,parallelView) <- load (runId parallelReview) >>= right
        parallelAttempt <- case parallelView of Service.Exercise value -> pure value; _ -> fail "Missing overlapping course review"
        card <- case runPlan parallelReview of
            entry:_ -> maybe (fail "Missing overlapping card") pure (entryCard entry)
            [] -> fail "Empty overlapping review"
        _ <- Service.reveal learning "learner" (attemptId parallelAttempt) >>= right
        let schedule = store (\conn -> SQL.query conn "SELECT schedule FROM review_schedules WHERE learner_id=? AND course=? AND card=?"
                ("learner" :: Text,cid,cardKey card) :: IO [SQL.Only Text])
        [SQL.Only prior] <- schedule
        _ <- submitAttempt learning "learner" (attemptId parallelAttempt) (SelfRate Good) >>= right
        [SQL.Only current] <- schedule
        event <- store (\conn -> SQL.query conn "SELECT before_schedule,after_schedule FROM review_events WHERE attempt_id=?"
            (SQL.Only (unAttemptId (attemptId parallelAttempt))) :: IO [(Maybe Text,Text)])
        assertEqual "An overlapping course review schedules from the latest shared memory, not its older session start" [(Just prior,current)] event
        next <- start cid cue Vocabulary
        assertBool ("Caught-up Vocabulary naturally offers the next unseen words: new run, got " <> show (runId next)) (runId next /= runId review)
        assertBool "Caught-up Vocabulary naturally offers the next unseen words: unseen" (all (\entry -> case entryActivity entry of
            StudyWord _ item -> Set.notMember item (introducedItems reviewed); _ -> False) (runPlan next))
        (_,_,stillLesson) <- load (runId lesson) >>= right
        assertEqual "Studying and reviewing vocabulary leaves the saved lesson intact" savedLesson stillLesson
        beforeCafeWords <- memoryRows learning "learner" cid
        cafe <- isolatedLesson learning "learner" course cue "cafe-orders"
        cafe1 <- acknowledge cafe
        cafe2 <- acknowledge cafe1
        cafe3 <- acknowledge cafe2
        afterCafeWords <- facts cid
        afterMemory <- memoryRows learning "learner" cid
        let drinkIds = map NamedItem ["water","tea","coffee"]
        assertEqual "A cafe lesson enrolls shared words without claiming grammar completion or recall: vocabulary" [] (filter (`Set.notMember` introducedItems afterCafeWords) drinkIds)
        assertBool "A cafe lesson enrolls shared words without claiming grammar completion or recall: lessons" ("cafe-orders" `notElem` completedLessons afterCafeWords)
        assertEqual "A cafe lesson enrolls shared words without claiming grammar completion or recall: memory" beforeCafeWords afterMemory
        wordQueue <- vocabularyReviews course . reviewQueue now course cue afterCafeWords Nothing <$> dueTimes learning "learner" cid
        assertEqual "Cafe words become available in Vocabulary through the same meaning records" (map MeaningRecall (map NamedItem ["coffee","tea","water"])) (map fst (firstReviews wordQueue))
        (_,_,cafeView) <- load (runId cafe3) >>= right
        case cafeView of Service.Exercise{} -> pure (); other -> assertFailure ("Word study leads directly into the original contextual cafe teaching, got " <> show other)
    course <- right (maybe (Left ("Missing German course" :: Text)) Right (Map.lookup "a1-de" (loadedCourses content)))
    now <- getCurrentTime
    let at = UTCTime (fromGregorian 2020 1 1) 0
        items = [item | MeaningReview item <- Map.elems (courseReviews course)]
        dueFacts = LearnerFacts (Set.fromList items) [] []
        queue = vocabularyReviews course (reviewQueue now course English dueFacts Nothing (Map.fromList [(MeaningRecall item,at) | item <- items]))
        plan = selectReviews queue (AttemptSeed 7)
    assertEqual "Due totals are uncapped and distinct from the bounded session selection: due" (length items) (length (dueReviews queue))
    assertBool "Due totals are uncapped and distinct from the bounded session selection: nonempty plan" (not (null plan))
    assertBool ("Due totals are uncapped and distinct from the bounded session selection: bounded plan, got " <> show (length plan)) (length plan < length items)
    assertEqual "Due totals are uncapped and distinct from the bounded session selection: first" [] (firstReviews queue)
    let earlyA = lexical "fox_N"
        earlyB = lexical "dog_N"
        boundary = lexical "house_N"
        future = lexical "car_N"
        firstA = lexical "red_A"
        firstB = lexical "cold_A"
        early = addUTCTime (-1) at
        sample = LearnerFacts (Set.fromList [firstA,firstB,boundary,earlyA,earlyB,future]) [] []
        times = Map.fromList [(MeaningRecall item,t) | (item,t) <- [(future,addUTCTime 1 at),(earlyA,early),(boundary,at),(earlyB,early)]]
        ordered = reviewQueue at course English sample Nothing times
    assertEqual "First reviews follow card order and due reviews include the boundary, breaking ties by card: due"
        (map MeaningRecall (sort [earlyA,earlyB] <> [boundary])) (map fst (dueReviews ordered))
    assertEqual "First reviews follow card order and due reviews include the boundary, breaking ties by card: first"
        (map MeaningRecall (sort [firstA,firstB])) (map fst (firstReviews ordered))
    let limited = reviewQueue at course English sample (Just (Set.fromList [boundary,firstA,future])) times
    assertEqual "Pool selection preserves the same due boundary: due" [MeaningRecall boundary] (map fst (dueReviews limited))
    assertEqual "Pool selection preserves the same due boundary: first" [MeaningRecall firstA] (map fst (firstReviews limited))

checkReviewScopes :: LoadedContent -> IO ()
checkReviewScopes content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        learner = "learner"
        cid = "a1-sv"
        revision = "fixture-build"
        start cue kind = right =<< startRequired learning learner cid (Just cue) kind
        pool = ReviewOnly (Just "familiar-things")
        inside = map lexical ["dog_N","fox_N"]
        outside = lexical "Greeting_Phrase"
        studyPlan = [PlanEntry (StudyWord (StepId ("study:" <> vocabKey item)) item) (AttemptSeed 1) | item <- outside : inside]
    study <- withAppDb db $ \conn -> do
        right =<< Store.initialize conn revision
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
        right =<< Store.startRun "fixture-build" conn learner (RunId "study") cid Vocabulary English studyPlan
    forM_ (zip [0..] studyPlan) $ \(position,entry) ->
        void (right =<< Service.acknowledge learning learner (runId study) position (entryStep entry))
    mixed <- start English MixedPractice
    allCards <- start English (ReviewOnly Nothing)
    scoped <- start English pool
    assertEqual "Mixed, all-cards, and pool review have distinct saved runs" 3 (length (nub (map runId [mixed,allCards,scoped])))
    assertBool "Pool reviews contain only eligible cards in the requested pool: all cards" (Just (MeaningRecall outside) `elem` map entryCard (runPlan allCards))
    assertEqual "Pool reviews contain only eligible cards in the requested pool: pool" (map (Just . MeaningRecall) inside) (map entryCard (runPlan scoped))
    (_,_,view) <- right =<< Service.loadRun learning learner (runId scoped)
    attempt <- case view of Service.Exercise value -> pure value; _ -> fail "Expected a pool review attempt"
    _ <- right =<< Service.reveal learning learner (attemptId attempt)
    _ <- right =<< submitAttempt learning learner (attemptId attempt) (SelfRate Good)
    resumed <- start French pool
    assertEqual "Same-pool resume preserves the saved cue, plan, and current position" (scoped{runCursor = 1}) resumed
    forM_ (runPlan mixed) $ \_ -> do
        (_,_,current) <- right =<< Service.loadRun learning learner (runId mixed)
        case current of
            Service.Exercise saved -> do
                _ <- right =<< Service.reveal learning learner (attemptId saved)
                void (right =<< submitAttempt learning learner (attemptId saved) (SelfRate Good))
            _ -> fail "Expected a frozen review"
    shared <- withAppDb db $ \conn -> SQL.query conn
        "SELECT first.after_schedule,second.before_schedule FROM review_events first JOIN review_events second USING (learner_id,course,card) WHERE first.attempt_id=? AND second.attempt_id<>first.attempt_id"
        (SQL.Only (unAttemptId (attemptId attempt))) :: IO [(Text,Maybe Text)]
    case shared of
        [(after,before)] -> assertEqual "The frozen mixed run scores the shared card against the scoped run's resulting schedule" (Just after) before
        other -> assertFailure ("The frozen mixed run scores the shared card against the scoped run's resulting schedule, got " <> show other)
    empty <- right =<< Service.start learning learner cid (Just English) MixedPractice
    assertEqual "With only future reviews and no covered exercises, starting creates no run" Nothing empty
    withAppDb db $ \conn -> insertSession conn "now" (StoredSession "practice" (CsrfToken "csrf") learner)
    page <- runSession (request (setPath defaultRequest{requestHeaders=[(hCookie,"palaver_session=practice; palaver_learner_language=en")]} "/courses/a1-sv/practice"))
        (mkApp disabledSpeechService learning)
    assertEqual "Caught-up learners see the practice empty state: status" status200 (simpleStatus page)
    assertBool "Caught-up learners see the practice empty state: message" ("No practice available yet." `T.isInfixOf` T.decodeUtf8 (BL.toStrict (simpleBody page)))

checkPlacement :: LoadedContent -> IO ()
checkPlacement content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        facts learner cid = store (\conn -> Store.loadFacts conn learner cid) >>= right
        exercise learner rid = do
            (_,_,view) <- right =<< Service.loadRun learning learner rid
            case view of Service.Exercise attempt -> pure attempt; _ -> fail "Expected a check exercise"
        setup learner rid = do
            (_,run,view) <- right =<< Service.loadRun learning learner rid
            let submit attempt answer = right =<< submitAttempt learning learner (attemptId attempt) answer
            case view of
                Service.RunFinished -> pure ()
                Service.Introduction _ -> do
                    entry <- case drop (runCursor run) (runPlan run) of e:_ -> pure e; _ -> fail "Missing setup introduction"
                    _ <- right =<< Service.acknowledge learning learner rid (runCursor run) (entryStep entry)
                    setup learner rid
                Service.Exercise attempt -> do
                    case attemptData attempt of
                        MatchData (MatchBoard pairs _) -> forM_ pairs $ \(MatchPair key _ _) -> do
                            _ <- submit attempt (MatchChoice MatchLeft key)
                            _ <- submit attempt (MatchChoice MatchRight key)
                            pure ()
                        ProductionData ProductionCard{productionAnswers=answer:_} -> submit attempt (Answer answer) >> pure ()
                        CommunicationData _ -> submit attempt FinishStudy >> pure ()
                        _ -> fail "Unexpected opening lesson task"
                    setup learner rid
        pass learner rid = do
            (_,run,view) <- right =<< Service.loadRun learning learner rid
            case view of
                Service.RunFinished -> assertEqual "All independently achieved responses pass the check" Completed (runStatus run)
                Service.Exercise attempt -> case attemptData attempt of
                    CommunicationData (CommunicationCard task material) -> do
                        assertEqual "Check cues and undisclosed tasks survive loading: cue" (runCueTag run) (attemptCueTag attempt)
                        assertBool "Check cues and undisclosed tasks survive loading: undisclosed" (not (isDisclosed (attemptExercise attempt)))
                        let answer = case task of
                                ResponseTask (ContextualReply Affirmative) _ _
                                    | runCourseId run == "a1-en", runCue run == German -> Answer "Yes."
                                _ -> Answer (partText (materialModel material))
                        done <- right =<< submitAttempt learning learner (attemptId attempt) answer
                        when (answer == Answer "Yes.") $ do
                            let receipt = attemptResult done
                            fmap resultSubmission receipt @?= Just (Answer "Yes.")
                            fmap outcomeClass (receipt >>= resultOutcome) @?= Just Achieved
                        duplicate <- right =<< submitAttempt learning learner (attemptId attempt) answer
                        assertEqual "Duplicate checked responses do not advance twice or duplicate placement" duplicate done
                        pass learner rid
                    _ -> fail "Unexpected check task"
                _ -> fail "Checks do not teach or prepare words before assessment"
    store $ \conn -> right =<< Store.initialize conn "fixture-build"
    forM_ (Map.elems (loadedCourses content)) $ \course -> forM_ (NE.toList (courseCues course)) $ \cue -> do
        let cid = courseId course
            learner = LearnerId ("placement-" <> unCourseId cid <> "-" <> languageTag cue)
        store $ \conn -> SQL.execute conn "INSERT INTO learners VALUES (?,'now','now')" (SQL.Only learner)
        denied <- startRequired learning learner cid (Just cue) (UnitCheck "cafe")
        void (left denied) -- A cafe check cannot skip unchecked earlier units
        let newcomer = LearnerId (unLearnerId learner <> "-new")
            opening = unitId (NE.head (courseUnits course))
        store $ \conn -> SQL.execute conn "INSERT INTO learners VALUES (?,'now','now')" (SQL.Only newcomer)
        openingRun <- right =<< startRequired learning newcomer cid (Just cue) (UnitCheck opening)
        assertEqual "The opening check assesses six fixed uses and two contextual replies" 8 (length (runPlan openingRun))
        forM_ [1::Int .. 6] $ \_ -> do
            attempt <- exercise newcomer (runId openingRun)
            case attemptData attempt of
                CommunicationData (CommunicationCard PhraseTask{} material) -> do
                    _ <- right =<< submitAttempt learning newcomer (attemptId attempt) (Answer (partText (materialModel material)))
                    pure ()
                _ -> fail "Expected a fixed-expression check"
        reply <- exercise newcomer (runId openingRun)
        conflicting <- case attemptData reply of
            CommunicationData (CommunicationCard _ material) -> case [answer | (answer,Conflicting) <- Map.toList (materialAnswers material)] of
                answer:_ -> pure answer
                _ -> fail "Missing opposite opening reply"
            _ -> fail "Expected a contextual reply check"
        _ <- right =<< submitAttempt learning newcomer (attemptId reply) (Answer conflicting)
        notPlaced <- facts newcomer cid
        assertEqual "A partial opening check creates no placement or enrollment: vocabulary" Set.empty (introducedItems notPlaced)
        assertEqual "A partial opening check creates no placement or enrollment: placement" [] (placedUnits notPlaced)
        replyLesson <- right =<< Service.learnFromCheck learning newcomer (runId openingRun) (attemptPosition reply) (Just cue)
        assertEqual "Failure at a reply returns to reply teaching, not unrelated vocabulary" (Guided "everyday-replies") (runKind replyLesson)
        openingRetry <- right =<< startRequired learning newcomer cid (Just cue) (UnitCheck opening)
        pass newcomer (runId openingRetry)
        placed <- facts newcomer cid
        openingMemory <- dueTimes learning newcomer cid
        assertEqual "Opening placement enrolls exactly the demonstrated phrases without invented lesson or review history: placement" [opening] (placedUnits placed)
        assertEqual "Opening placement enrolls exactly the demonstrated phrases without invented lesson or review history: lessons" [] (completedLessons placed)
        assertEqual "Opening placement enrolls exactly the demonstrated phrases without invented lesson or review history: memory" Map.empty openingMemory
        assertEqual "Opening placement enrolls exactly the demonstrated phrases without invented lesson or review history: vocabulary" 6 (length (introducedItems placed))
        assertEqual "A new learner can enter the course after the opening unit by assessment" (Just "name-exchange") (fmap (lessonId . snd) (coursePosition course placed))
        openingTime <- getCurrentTime
        let openingQueue = reviewQueue openingTime course cue placed Nothing openingMemory
        assertEqual "The six phrases and two reply objectives share existing first-review records" 8 (length (firstReviews openingQueue))
        forM_ ["first-contact","everyday-replies"] $ \lesson -> do
            run <- right =<< startRequired learning learner cid (Just cue) (Guided lesson)
            setup learner (runId run)
        initial <- facts learner cid
        initialMemory <- memoryRows learning learner cid
        leaving <- right =<< startRequired learning learner cid (Just cue) (UnitCheck "conversation")
        forM_ [1::Int .. 3] $ \_ -> do
            attempt <- exercise learner (runId leaving)
            case attemptData attempt of
                CommunicationData (CommunicationCard _ material) -> do
                    _ <- right =<< submitAttempt learning learner (attemptId attempt) (Answer (partText (materialModel material)))
                    pure ()
                _ -> fail "Expected checked name exchange"
        stale <- Service.learnFromCheck learning learner (runId leaving) 0 (Just cue)
        void (left stale) -- A stale leave cannot open the next check objective
        shown <- exercise learner (runId leaving)
        learned <- right =<< Service.learnFromCheck learning learner (runId leaving) (attemptPosition shown) (Just cue)
        repeated <- right =<< Service.learnFromCheck learning learner (runId leaving) (attemptPosition shown) (Just cue)
        assertEqual "Leaving at a lesson boundary and repeating the request returns to the same current lesson: kind" (Guided "conversation-repair") (runKind learned)
        assertEqual "Leaving at a lesson boundary and repeating the request returns to the same current lesson: repeat" learned repeated
        afterLeaving <- facts learner cid
        assertEqual "Leaving a partial check grants neither placement nor vocabulary credit" initial afterLeaving
        forM_ [unitId unit | unit <- NE.toList (courseUnits course),unitId unit /= opening,Map.member (unitId unit) (courseUnitChecks course)] $ \unit -> do
            before <- facts learner cid
            assertBool "Each next check becomes ready after earlier units are covered" (isJust (readyUnitCheck course (coursePosition course before) unit))
            run <- right =<< startRequired learning learner cid (Just cue) (UnitCheck unit)
            resumed <- right =<< startRequired learning learner cid (Just (courseTarget course)) (UnitCheck unit)
            assertEqual "Restarting an unfinished check preserves its cue and plan" resumed run
            active <- store (\conn -> right =<< Store.activeRuns "fixture-build" conn learner cid)
            assertEqual "Learn resumes the current unit check" (Just (ResumeCheck run)) ((nextCourseAction active <$> coursePosition course before))
            attempt <- exercise learner (runId run)
            unknown <- right =<< submitAttempt learning learner (attemptId attempt) (Answer "unreviewed unit-check answer")
            assertEqual "Unknown input remains pending, not failed or credited" Nothing (attemptResult unknown)
            forM_ [FinishStudy,FinishAssisted,FinishUnassessed,SelfRate Good] $ \submission -> do
                invalid <- submitAttempt learning learner (attemptId attempt) submission
                void (left invalid) -- No acknowledgement, reveal completion or self-rating can pass a check
            revealed <- Service.reveal learning learner (attemptId attempt)
            void (left revealed) -- The reveal endpoint cannot disclose check answers
            if unit == "cafe" then do
                lesson <- right =<< startRequired learning learner cid (Just cue) (Guided "cafe-orders")
                (_,savedRun,savedView) <- right =<< Service.loadRun learning learner (runId lesson)
                wrong <- case attemptData attempt of
                    CommunicationData (CommunicationCard _ material) -> case [answer | (answer,Conflicting) <- Map.toList (materialAnswers material)] of
                        answer:_ -> pure answer; _ -> fail "Missing cafe contrast"
                    _ -> fail "Missing cafe check"
                _ <- right =<< submitAttempt learning learner (attemptId attempt) (Answer wrong)
                (_,failed,_) <- right =<< Service.loadRun learning learner (runId run)
                afterFailure <- facts learner cid
                assertEqual "A conflicting response ends the check without changing course or review evidence: status" NeedsPractice (runStatus failed)
                assertEqual "A conflicting response ends the check without changing course or review evidence: facts" before afterFailure
                returned <- right =<< Service.learnFromCheck learning learner (runId run) (attemptPosition attempt) (Just cue)
                (_,reloadedRun,reloadedView) <- right =<< Service.loadRun learning learner (runId lesson)
                assertEqual "Revisiting the relevant lesson preserves its saved step: run" (runId lesson) (runId returned)
                assertEqual "Revisiting the relevant lesson preserves its saved step: step" (savedRun,savedView) (reloadedRun,reloadedView)
                retry <- right =<< startRequired learning learner cid (Just cue) (UnitCheck unit)
                pass learner (runId retry)
              else pass learner (runId run)
            after <- facts learner cid
            memory <- memoryRows learning learner cid
            assertBool "Placement advances a unit without manufacturing lesson completions or review memories: placement" (unit `elem` placedUnits after)
            assertEqual "Placement advances a unit without manufacturing lesson completions or review memories: lessons" (completedLessons initial) (completedLessons after)
            assertEqual "Placement advances a unit without manufacturing lesson completions or review memories: memory" initialMemory memory
            when (unit == "cafe") $ do
                let credits = [(selected,items) | entry@(PlanEntry (CheckStep _ _ _ items) _) <- runPlan run,
                        Right (CommunicationData (CommunicationCard (EverydayTask selected _) _)) <- [resolveTask course run entry]]
                lookup RequestBill credits @?= Just [NamedItem "ask-for-bill"]
                lookup (ReplyAvailability Available Coffee) credits @?= Just []
                assertEqual "Only demonstrated café words and its fixed expression join shared vocabulary"
                    [] (filter (`Set.notMember` introducedItems after) (map NamedItem ["water","tea","coffee","ask-for-bill"]))
                now <- getCurrentTime
                queue <- reviewQueue now course cue after Nothing <$> dueTimes learning learner cid
                assertEqual "Placed material is eligible for shared first review without an invented schedule"
                    [] (filter (`notElem` map fst (firstReviews queue)) (map (ConstructionRecall . ReviewFamilyId) ["request-drink","ask-availability","reply-availability","drink-preference","request-bill"]))
        final <- facts learner cid
        assertEqual "Passing the unit checks completes the main course" Nothing (coursePosition course final)
        when (courseTargetTag course `elem` ["sv","de"]) $ assertBool "Placement in shared units does not satisfy an unrelated optional grammar prerequisite"
            (not (lessonReady course final "simple-descriptions"))
        now <- getCurrentTime
        let practice = practiceAt now course cue final (AttemptSeed 17)
        assertBool "Placed material supports mixed practice" (not (null practice))

checkGrammarTeaching :: LoadedContent -> IO ()
checkGrammarTeaching content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
    store $ \conn -> right =<< Store.initialize conn "fixture-build"
    forM_ [("cafe-preferences",ExpressPreference DoesNotLike Tea,3,
        [("a1-en","I don't like tea","I like tea"),("a1-de","ich mag Tee nicht","ich mag Tee")
        ,("a1-sv","jag tycker inte om te","jag tycker om te"),("a1-fi","en pidä teestä","pidän teestä")
        ,("a1-cs","nemám ráda čaj","mám ráda čaj"),("a1-fr","je n'aime pas le thé","j'aime le thé")
        ,("mandarin-writing","我不喜欢茶","我喜欢茶")])
        ,("cafe-availability",AskAvailability Coffee,4,
        [("a1-en","Do you have coffee?","Do you have tea?"),("a1-de","Haben Sie Kaffee?","Haben Sie Tee?")
        ,("a1-sv","Har ni kaffe?","Har ni te?"),("a1-fi","Onko teillä kahvia?","Onko teillä teetä?")
        ,("a1-cs","Máte kávu?","Máte čaj?"),("a1-fr","Vous avez du café ?","Vous avez du thé ?")
        ,("mandarin-writing","有咖啡吗？","有茶吗？")])
        ,("quantities",RequestQuantity Three Apple,4,
        [("a1-en","three apples please","two apples please"),("a1-de","drei Äpfel bitte","zwei Äpfel bitte")
        ,("a1-sv","tre äpplen tack","två äpplen tack"),("a1-fi","kolme omenaa kiitos","kaksi omenaa kiitos")
        ,("a1-cs","tři jablka prosím","dvě jablka prosím"),("a1-fr","trois pommes s'il vous plaît","deux pommes s'il vous plaît")
        ,("mandarin-writing","请给我三个苹果","请给我两个苹果")])]
        $ \(lesson,transferCase,workedCount,answers) -> forM_ answers $ \(cid,answer,conflictingAnswer) -> do
        course <- right (maybe (Left cid) Right (Map.lookup cid (loadedCourses content)))
        forM_ (lessonCuesFor course lesson) $ \cue -> do
            let learner = LearnerId ("grammar-" <> unLessonId lesson <> "-" <> unCourseId cid <> "-" <> languageTag cue)
            store $ \conn -> SQL.execute conn "INSERT INTO learners VALUES (?,'now','now')" (SQL.Only learner)
            run <- isolatedLesson learning learner course cue lesson
            let finish seen contexts transferred = do
                    (_,current,view) <- right =<< Service.loadRun learning learner (runId run)
                    case view of
                        Service.RunFinished -> do
                            assertEqual "Worked forms support an unseen application: worked forms" workedCount (length seen)
                            assertBool "Worked forms support an unseen application: transfer" transferred
                            facts <- store (\conn -> Store.loadFacts conn learner cid) >>= right
                            memory <- memoryRows learning learner cid
                            assertEqual "Grammar teaching completes the lesson without inventing a review history: lessons" [lesson] (completedLessons facts)
                            assertEqual "Grammar teaching completes the lesson without inventing a review history: memory" Map.empty memory
                        Service.Introduction _ -> do
                            step <- case drop (runCursor current) (runPlan current) of entry:_ -> pure (entryStep entry); [] -> fail "Missing grammar vocabulary"
                            _ <- right =<< Service.acknowledge learning learner (runId run) (runCursor current) step
                            finish seen contexts transferred
                        Service.Exercise attempt -> case attemptData attempt of
                            CommunicationData (CommunicationCard selected material) -> case materialAssessment material of
                                Study -> do
                                    _ <- right =<< submitAttempt learning learner (attemptId attempt) FinishStudy
                                    finish (partText (materialModel material):seen) (map partText (materialContext material) <> contexts) transferred
                                TypedRecall -> do
                                    let transfer = selected == EverydayTask transferCase TypedRecall
                                        visibleContext = map partText (materialContext material) <> contexts
                                    if transfer then do
                                        assertBool "The transfer answer was not displayed as a worked sentence or as dialogue context"
                                            (partText (materialModel material) `notElem` (seen <> visibleContext))
                                        wrong <- right =<< submitAttempt learning learner (attemptId attempt) (Answer conflictingAnswer)
                                        assertEqual "The wrong polarity, drink or quantity does not complete grammar practice" Nothing (attemptResult wrong)
                                        unknown <- right =<< submitAttempt learning learner (attemptId attempt) (Answer "unreviewed grammar answer")
                                        assertEqual "An unsupported answer remains retryable and does not count as success" Nothing (attemptResult unknown)
                                      else assertBool "Guided retrieval follows its worked example" (partText (materialModel material) `elem` seen)
                                    done <- right =<< submitAttempt learning learner (attemptId attempt)
                                        (Answer (if transfer then answer else partText (materialModel material)))
                                    case fmap resultEvidence (attemptResult done) of
                                        Just (AutomaticResponse _ Achieved) -> pure ()
                                        other -> assertFailure ("Reviewed forms satisfy the taught pattern, including contextual noun forms and Czech feminine agreement, got " <> show other)
                                    finish seen visibleContext (transferred || transfer)
                                _ -> fail "Unexpected grammar exercise mode"
                            _ -> fail "Unexpected grammar exercise"
            finish [] [] False

checkLessonVocabulary :: LoadedContent -> IO ()
checkLessonVocabulary content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        emptyFacts = LearnerFacts Set.empty [] []
        drinks = map NamedItem ["coffee","tea"]
        introductions run = [item | entry <- runPlan run,StudyWord _ item <- [entryActivity entry]]
    store $ \conn -> do
        right =<< Store.initialize conn "fixture-build"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        let cid = courseId course
            requirement = Map.lookup "cafe-preferences" (courseLessonVocabulary course)
            beforePreferences = map lessonId (takeWhile ((/= "cafe-preferences") . lessonId) (courseLessons course))
        assertEqual "Preference tasks explicitly need coffee and tea, without unrelated water" (Just drinks) requirement
        assertEqual "Vocabulary prioritizes the words needed by the next lesson over gaps in earlier completed material" drinks (take 2 (map itemId (nextVocabulary course emptyFacts{completedLessons=beforePreferences})))
        preferences <- maybe (assertFailure "Missing cafe-preferences lesson") pure (findLesson course "cafe-preferences")
        forM_ (lessonCuesFor course "cafe-preferences") $ \cue -> do
            plan <- right (guidedPlan course cue emptyFacts preferences (AttemptSeed 17))
            let added = [item | entry <- plan,StudyWord _ item <- [entryActivity entry]]
            assertEqual "Every published cue can prepare a lesson's missing words without vocabulary homework" drinks added
            knownPlan <- right (guidedPlan course cue emptyFacts{introducedItems=Set.fromList drinks} preferences (AttemptSeed 17))
            assertBool "Shared vocabulary study removes only redundant preparation"
                (not (any (\entry -> case entryActivity entry of StudyWord{} -> True; _ -> False) knownPlan))
        run <- isolatedLesson learning "learner" course (courseDefaultCue course) "cafe-preferences"
        assertEqual "Prepared words are frozen in the actual guided session" drinks (introductions run)
        (_,saved,firstView) <- right =<< Service.loadRun learning "learner" (runId run)
        assertEqual "A persisted guided preparation reloads as the shared study card: run" run saved
        case firstView of
            Service.Introduction item -> assertEqual "A persisted guided preparation reloads as the shared study card: item" (NamedItem "coffee") (itemId (presentedItem item))
            other -> assertFailure ("A persisted guided preparation reloads as the shared study card, got " <> show other)
        let acknowledge selected = case drop (runCursor selected) (runPlan selected) of
                entry:_ -> right =<< Service.acknowledge learning "learner" (runId selected) (runCursor selected) (entryStep entry)
                [] -> fail "Missing preparation"
        first <- acknowledge run
        again <- acknowledge run
        assertEqual "Repeating a preparation acknowledgement does not enroll or advance another word" first again
        second <- acknowledge first
        facts <- store (\conn -> Store.loadFacts conn "learner" cid) >>= right
        memory <- memoryRows learning "learner" cid
        assertEqual "Lesson preparation shares enrollment without awarding grammar completion or recall: vocabulary" [] (filter (`Set.notMember` introducedItems facts) drinks)
        assertEqual "Lesson preparation shares enrollment without awarding grammar completion or recall: lessons" [] (completedLessons facts)
        assertEqual "Lesson preparation shares enrollment without awarding grammar completion or recall: memory" Map.empty memory
        (_,_,contextual) <- right =<< Service.loadRun learning "learner" (runId second)
        case contextual of
            Service.Exercise a -> case attemptData a of
                CommunicationData (CommunicationCard _ material) -> assertEqual "Preparation leads directly to the original contextual teaching" Study (materialAssessment material)
                other -> assertFailure ("Preparation leads directly to the original contextual teaching, got " <> show other)
            other -> assertFailure ("Preparation leads directly to the original contextual teaching, got " <> show other)
        cafe <- isolatedLesson learning "learner" course (courseDefaultCue course) "cafe-orders"
        assertEqual "A second lesson introduces only its remaining word, sharing the branch's prior enrollment" 1 (length (introductions cafe))
        resumed <- right =<< startRequired learning "learner" cid (Just French) (Guided "cafe-preferences")
        assertEqual "Branching and changing cue preserve the original prepared lesson: run" (runId run) (runId resumed)
        assertEqual "Branching and changing cue preserve the original prepared lesson: cursor" (runCursor second) (runCursor resumed)
    german <- right (maybe (Left ("Missing German course" :: Text)) Right (Map.lookup "a1-de" (loadedCourses content)))
    forM_ ["things-two","simple-descriptions"] $ \lesson ->
        assertBool "Knowing all words does not bypass an implicit or explicit grammatical prerequisite"
            (not (lessonReady german emptyFacts{introducedItems=Map.keysSet (courseVocabulary german)} lesson))
    assertBool "After article instruction, missing nouns can be prepared without completing an unrelated vocabulary lesson"
        (lessonReady german emptyFacts{completedLessons=["things-one"]} "simple-descriptions")

practiceAt :: UTCTime -> CompiledCourse -> Language -> LearnerFacts -> AttemptSeed -> [PlanEntry]
practiceAt now course cue facts = mixedPracticePlan course cue facts (reviewQueue now course cue facts Nothing Map.empty)

checkMixedPractice :: LoadedContent -> IO ()
checkMixedPractice content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        facts cid = store (\conn -> Store.loadFacts conn "learner" cid) >>= right
        submit attempt action = submitAttempt learning "learner" (attemptId attempt) action >>= right
        finish rid = do
            (_,run,view) <- Service.loadRun learning "learner" rid >>= right
            case view of
                Service.RunFinished -> pure ()
                Service.Introduction _ -> do
                    sid <- case drop (runCursor run) (runPlan run) of entry:_ -> pure (entryStep entry); [] -> fail "Missing introduction"
                    _ <- Service.acknowledge learning "learner" rid (runCursor run) sid >>= right
                    finish rid
                Service.Exercise attempt -> do
                    before <- memoryRows learning "learner" (runCourseId run)
                    case attemptData attempt of
                        MeaningData{} -> do
                            _ <- Service.reveal learning "learner" (attemptId attempt) >>= right
                            _ <- submit attempt (SelfRate Good)
                            pure ()
                        MatchData (MatchBoard pairs _) -> forM_ pairs $ \(MatchPair key _ _) -> do
                            _ <- submit attempt (MatchChoice MatchLeft key)
                            _ <- submit attempt (MatchChoice MatchRight key)
                            pure ()
                        ProductionData ProductionCard{productionAnswers=answer:_} -> do
                            _ <- submit attempt (Answer answer)
                            pure ()
                        CommunicationData (CommunicationCard _ material) -> do
                            _ <- submit attempt (if materialAssessment material == Study then FinishStudy else Answer (partText (materialModel material)))
                            pure ()
                        _ -> fail "Unexpected first-contact practice format"
                    after <- memoryRows learning "learner" (runCourseId run)
                    unless (isReviewAttempt run attempt) $ assertEqual "Unassessed consolidation never claims a scheduled recall" after before
                    finish rid
    store $ \conn -> do
        right =<< Store.initialize conn "fixture-build"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        let cid = courseId course
            cue = courseDefaultCue course
            fresh = LearnerFacts Set.empty [] []
        now <- getCurrentTime
        first <- right (maybe (Left cid) Right (findLesson course "first-contact"))
        let taught = LearnerFacts (Set.fromList (lessonVocabulary first)) ["first-contact"] []
        forM_ (NE.toList (courseCues course)) $ \locale -> do
            let empty = practiceAt now course locale fresh (AttemptSeed 7)
                plan = practiceAt now course locale taught (AttemptSeed 7)
            assertEqual "Mixed practice has a truthful empty state and bounded sessions on all 42 routes: empty" [] empty
            assertBool "Mixed practice has a truthful empty state and bounded sessions on all 42 routes: nonempty" (not (null plan))
            assertBool ("Mixed practice has a truthful empty state and bounded sessions on all 42 routes: bounded, got " <> show (length plan)) (length plan <= 10)
            assertBool "Mixed practice includes taught exercises alongside scheduled cards"
                (any (\entry -> case entryActivity entry of PracticeStep "first-contact" _ -> True; _ -> False) plan)
            assertBool "Unlearned grammar and unrelated lessons cannot enter beginner practice" (all (\entry -> case entryActivity entry of
                    RecallCard (VocabularyBinding MeaningRecall{}) -> True
                    PracticeStep "first-contact" _ -> True
                    _ -> False) plan)
            assertEqual "A mixed session cannot repeat a card or exercise" (length plan) (length (nub (map entryStep plan)))
        lesson <- startRequired learning "learner" cid (Just cue) (Guided "first-contact") >>= right
        finish (runId lesson)
        branch <- startRequired learning "learner" cid (Just cue) (Guided "everyday-replies") >>= right
        (_,_,saved) <- Service.loadRun learning "learner" (runId branch) >>= right
        forM_ [1 :: Int,2] $ \_ -> do
            run <- startRequired learning "learner" cid (Just cue) MixedPractice >>= right
            otherCue <- case filter (/= cue) (NE.toList (courseCues course)) of value:_ -> pure value; [] -> fail "Missing cue"
            resumed <- startRequired learning "learner" cid (Just otherCue) MixedPractice >>= right
            assertEqual "Mixed practice freezes its plan and cue when resumed" run resumed
            finish (runId run)
        after <- facts cid
        queue <- reviewQueue now course cue after Nothing <$> dueTimes learning "learner" cid
        let extra = mixedPracticePlan course cue after queue (AttemptSeed 9)
        assertEqual "Caught-up learners can still practise eligible material: due" [] (dueReviews queue)
        assertEqual "Caught-up learners can still practise eligible material: first" [] (firstReviews queue)
        assertBool "Caught-up learners can still practise eligible material: practice" (not (null extra))
        assertEqual "A fresh caught-up session uses only covered exercises" (Nothing <$ extra) (map entryCard extra)
        let eventCount = store (\conn -> SQL.query conn "SELECT COUNT(*) FROM review_events WHERE learner_id=? AND course=?"
                ("learner" :: Text,cid) :: IO [SQL.Only Int])
        beforeEvents <- eventCount
        beforePractice <- memoryRows learning "learner" cid
        caughtUp <- right =<< startRequired learning "learner" cid (Just cue) MixedPractice
        finish (runId caughtUp)
        afterEvents <- eventCount
        afterPractice <- memoryRows learning "learner" cid
        assertEqual "Completing caught-up practice preserves review history and memory: events" beforeEvents afterEvents
        assertEqual "Completing caught-up practice preserves review history and memory: memory" beforePractice afterPractice
        (_,_,returned) <- Service.loadRun learning "learner" (runId branch) >>= right
        assertEqual "Mixed practice leaves the unfinished course lesson and course position intact: lessons" ["first-contact"] (completedLessons after)
        assertEqual "Mixed practice leaves the unfinished course lesson and course position intact: lesson" saved returned
    german <- right (maybe (Left ("a1-de" :: Text)) Right (Map.lookup "a1-de" (loadedCourses content)))
    now <- getCurrentTime
    let allKnown = LearnerFacts (Map.keysSet (courseVocabulary german)) (reverse (map lessonId (allLessons german))) []
    let broad = practiceAt now german English allKnown (AttemptSeed 7)
    let sourceTasks = [spec | PlanEntry (PracticeStep lesson sid) _ <- broad
            ,Just source <- [findLesson german lesson],Just (Task spec) <- [lookup sid (NE.toList (lessonSteps source))]]
    assertBool "Progress opens the existing productive and description formats in mixed practice: production"
        (any (\spec -> case spec of Produce{} -> True; _ -> False) sourceTasks)
    assertBool "Progress opens the existing productive and description formats in mixed practice: description"
        (any (\spec -> case spec of Describe{} -> True; _ -> False) sourceTasks)
    swedish <- right (maybe (Left ("a1-sv" :: Text)) Right (Map.lookup "a1-sv" (loadedCourses content)))
    let swedishFacts = LearnerFacts (Map.keysSet (courseVocabulary swedish)) (reverse (map lessonId (allLessons swedish))) []
    let swedishPlan = practiceAt now swedish English swedishFacts (AttemptSeed 11)
    entry <- case [entry | entry@(PlanEntry (PracticeStep lesson sid) _) <- swedishPlan
        ,Just source <- [findLesson swedish lesson],Just (Task Cloze{}) <- [lookup sid (NE.toList (lessonSteps source))]] of
        chosen:_ -> pure chosen
        [] -> fail "Mixed practice lost the Swedish cloze activity"
    before <- facts "a1-sv"
    run <- store (\conn -> Store.startRun "fixture-build" conn "learner" (RunId "mixed-cloze") "a1-sv" MixedPractice English [entry]) >>= right
    (_,_,view) <- Service.loadRun learning "learner" (runId run) >>= right
    case view of
        Service.Exercise attempt | ClozeData (ClozeCard _ _ correct _ _) <- attemptData attempt -> do
            saved <- submit attempt (Answer correct)
            repeated <- submit attempt (Answer correct)
            assertEqual "Mixed cloze completes once as consolidation, without an invented recall objective: repeat" saved repeated
            assertEqual "Mixed cloze completes once as consolidation, without an invented recall objective: evidence" (Just GuidedPractice) (fmap resultEvidence (attemptResult saved))
        _ -> fail "Mixed cloze did not use the existing task renderer and evaluator"
    after <- facts "a1-sv"
    assertEqual "A mixed cloze task changes neither course placement nor shared review records" after before

checkFixedExpressions :: LoadedContent -> IO ()
checkFixedExpressions content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        item = NamedItem "ask-for-bill"
        family = ConstructionRecall (ReviewFamilyId "request-bill")
        exercise learner rid = do
            (_,_,view) <- Service.loadRun learning learner rid >>= right
            case view of Service.Exercise attempt -> pure attempt; _ -> fail "Expected a phrase exercise"
        acknowledge learner run = case runPlan run of
            entry:_ -> Service.acknowledge learning learner (runId run) 0 (entryStep entry)
            [] -> fail "Expected a planned study step"
    store (\conn -> right =<< Store.initialize conn "fixture-build")
    forM_ (Map.elems (loadedCourses content)) $ \course -> forM_ [False,True] $ \vocabularyFirst -> do
        let learner = LearnerId (unCourseId (courseId course) <> if vocabularyFirst then "-words" else "-lesson")
            cue = courseDefaultCue course
            facts = store (\conn -> Store.loadFacts conn learner (courseId course)) >>= right
            start = startRequired learning learner (courseId course) (Just cue)
            submit attempt action = submitAttempt learning learner (attemptId attempt) action >>= right
        store (\conn -> SQL.execute conn "INSERT INTO learners VALUES (?,'now','now')" (SQL.Only learner))
        model <- right (maybe (Left ("Missing bill phrase" :: Text)) (Right . itemStudyForm) (Map.lookup item (courseVocabulary course)))
        when vocabularyFirst $ do
            -- Study only this word, not every vocabulary batch before it.
            run <- store (\conn -> Store.startRun "fixture-build" conn learner (RunId (unLearnerId learner))
                (courseId course) Vocabulary cue [PlanEntry (StudyWord (StepId ("study:" <> vocabKey item)) item) (AttemptSeed 17)]) >>= right
            _ <- acknowledge learner run >>= right
            pure ()
        run <- isolatedLesson learning learner course cue "cafe-bill"
        assertEqual "Vocabulary-first study retains contextual teaching and required course practice" 2 (length (runPlan run))
        study <- exercise learner (runId run)
        before <- facts
        entry <- maybe (fail "Missing café-bill exercise") pure (entryAt run 0)
        direct <- store (\conn -> Store.acknowledge "fixture-build" conn learner (runId run) 0 (entryStep entry))
        void (left direct) -- The store rejects Continue on the contextual café-bill exercise
        bypass <- acknowledge learner run
        void (left bypass) -- The introduction endpoint cannot bypass contextual teaching
        alreadyShown <- Service.reveal learning learner (attemptId study)
        assertEqual "Study already displays the model" (Left ActivityConflict) alreadyShown
        passive <- facts
        assertEqual "Loading or revealing a contextual example does not enroll its phrase" before passive
        learned <- submit study FinishStudy
        repeated <- submit study FinishStudy
        after <- facts
        memory <- memoryRows learning learner (courseId course)
        assertEqual "Study atomically enrolls one shared phrase without lesson completion or recall evidence: repeat" learned repeated
        assertEqual "Study atomically enrolls one shared phrase without lesson completion or recall evidence: vocabulary" (Set.singleton item) (introducedItems after)
        assertEqual "Study atomically enrolls one shared phrase without lesson completion or recall evidence: lessons" [] (completedLessons after)
        assertEqual "Study atomically enrolls one shared phrase without lesson completion or recall evidence: memory" Map.empty memory
        resumed <- store (\conn -> Store.findRun "fixture-build" conn learner (runId run)) >>= right
        assertEqual "Retrying study does not consume the required recall: cursor" 1 (runCursor resumed)
        assertEqual "Retrying study does not consume the required recall: status" Active (runStatus resumed)
        review <- start Vocabulary >>= right
        assertEqual "Vocabulary reuses the phrase's existing communicative objective" [Just family] (map entryCard (runPlan review))
        recalled <- exercise learner (runId review)
        answered <- submit recalled (Answer model)
        duplicate <- submit recalled (Answer model)
        reviewed <- facts
        times <- dueTimes learning learner (courseId course)
        priorMemory <- memoryRows learning learner (courseId course)
        assertEqual "Phrase recall has one schedule and does not advance course position: repeat" answered duplicate
        assertEqual "Phrase recall has one schedule and does not advance course position: schedules" [family] (Map.keys times)
        assertEqual "Phrase recall has one schedule and does not advance course position: lessons" [] (completedLessons reviewed)
        now <- getCurrentTime
        let queue = reviewQueue now course cue reviewed Nothing times
        assertEqual "Course review sees the same completed phrase assessment: due" [] (dueReviews queue)
        assertEqual "Course review sees the same completed phrase assessment: first" [] (firstReviews queue)
        required <- exercise learner (runId run)
        _ <- submit required (Answer model)
        finished <- facts
        finalMemory <- memoryRows learning learner (courseId course)
        assertEqual "Required contextual practice remains available and does not duplicate the vocabulary review: lessons" ["cafe-bill"] (completedLessons finished)
        assertEqual "Required contextual practice remains available and does not duplicate the vocabulary review: memory" priorMemory finalMemory

checkSessions :: LoadedContent -> IO ()
checkSessions content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        load = Service.loadRun learning "learner"
        submit attempt action = submitAttempt learning "learner" (attemptId attempt) action >>= right
        nextExercise rid = do
            (_,run,view) <- load rid >>= right
            case view of
                Service.Exercise attempt -> pure attempt
                Service.Introduction _ -> do
                    step <- case drop (runCursor run) (runPlan run) of entry:_ -> pure (entryStep entry); [] -> fail "Missing introduction"
                    _ <- Service.acknowledge learning "learner" rid (runCursor run) step >>= right
                    nextExercise rid
                Service.RunFinished -> fail "Expected a required exercise"
        finishBranch rid = do
            (_,_,view) <- load rid >>= right
            case view of
                Service.RunFinished -> pure ()
                Service.Introduction _ -> nextExercise rid >> finishBranch rid
                Service.Exercise attempt | CommunicationData (CommunicationCard _ material) <- attemptData attempt -> do
                    if materialAssessment material == Study then do
                        _ <- submit attempt FinishStudy
                        pure ()
                      else do
                        _ <- Service.reveal learning "learner" (attemptId attempt) >>= right
                        _ <- submit attempt FinishAssisted
                        pure ()
                    finishBranch rid
                _ -> fail "Unexpected reply activity"
    store $ \conn -> do
        right =<< Store.initialize conn "fixture-build"
        SQL.execute_ conn "INSERT INTO learners VALUES ('learner','now','now')"
    forM_ (Map.elems (loadedCourses content)) $ \course -> do
        let cid = courseId course
            cue = courseDefaultCue course
        otherCue <- case filter (/= cue) (NE.toList (courseCues course)) of x:_ -> pure x; [] -> fail "Missing alternative cue"
        mainRun <- startRequired learning "learner" cid (Just cue) (Guided "first-contact") >>= right
        check <- startRequired learning "learner" cid (Just otherCue) (UnitCheck (unitId (NE.head (courseUnits course)))) >>= right
        forM_ [1::Int .. 6] $ \_ -> do
            checked <- nextExercise (runId check)
            case attemptData checked of
                CommunicationData (CommunicationCard _ material) -> submit checked (Answer (partText (materialModel material))) >> pure ()
                _ -> fail "Expected opening check"
        shown <- nextExercise (runId check)
        let leave = Service.learnFromCheck learning "learner" (runId check) (attemptPosition shown) (Just otherCue)
        branch <- leave >>= right
        resumed <- startRequired learning "learner" cid (Just otherCue) (Guided "first-contact") >>= right
        assertEqual "Starting another lesson preserves the first session and its original cue: session" mainRun resumed
        assertEqual "Starting another lesson preserves the first session and its original cue: cue" otherCue (runCue branch)
        attempt <- nextExercise (runId mainRun)
        assertEqual "Attempts created after branching inherit the session cue" cue (attemptCue attempt)
        finishBranch (runId branch)
        facts <- store (\conn -> Store.loadFacts conn "learner" cid) >>= right
        active <- store (\conn -> Store.activeRuns "fixture-build" conn "learner" cid) >>= right
        assertEqual "Completing a later lesson does not replace or skip the unfinished course position: lessons" ["everyday-replies"] (completedLessons facts)
        case nextCourseAction active <$> coursePosition course facts of
            Just (ResumeLesson run) -> assertEqual "Completing a later lesson does not replace or skip the unfinished course position: resume" (runId mainRun) (runId run)
            other -> assertFailure ("Completing a later lesson does not replace or skip the unfinished course position, got " <> show other)
        replay <- startRequired learning "learner" cid (Just otherCue) (Guided "everyday-replies") >>= right
        assertBool ("A completed lesson can be replayed without ending the course session: new run, got " <> show (runId replay)) (runId replay /= runId branch)
        assertEqual "A completed lesson can be replayed without ending the course session: cursor" 0 (runCursor replay)
        destination <- leave >>= right
        assertEqual "A repeated departure returns the completed teaching run: run" (runId branch) (runId destination)
        assertEqual "A repeated departure returns the completed teaching run: status" Completed (runStatus destination)
        review <- right =<< startRequired learning "learner" cid (Just otherCue) (ReviewOnly Nothing)
        reviewAttempt <- nextExercise (runId review)
        _ <- Service.reveal learning "learner" (attemptId reviewAttempt) >>= right
        _ <- submit reviewAttempt (case attemptData reviewAttempt of
            CommunicationData (CommunicationCard _ material) | materialAssessment material == TypedRecall -> FinishAssisted
            _ -> SelfRate Good)
        resumedReview <- right =<< startRequired learning "learner" cid (Just cue) (ReviewOnly Nothing)
        assertEqual "Review resume keeps its plan, position and cue" (review{runCursor = 1}) resumedReview
        nextReview <- nextExercise (runId review)
        assertEqual "A later review card uses the original session presentation" otherCue (attemptCue nextReview)
        _ <- store (\conn -> Store.abandonRun "fixture-build" conn "learner" (runId replay))
        stillMain <- load (runId mainRun) >>= right
        case stillMain of
            (_,run,Service.Exercise saved) -> do
                assertEqual "Ending a replay leaves the course's exact unfinished attempt intact: status" Active (runStatus run)
                assertEqual "Ending a replay leaves the course's exact unfinished attempt intact: attempt" attempt saved
            (_,_,other) -> assertFailure ("Ending a replay leaves the course's exact unfinished attempt intact, got " <> show other)
        foreignRun <- Service.loadRun learning "another-learner" (runId mainRun)
        void (left (fmap (\(_,run,view) -> (run,view)) foreignRun)) -- Saved sessions remain private to their learner
    extra <- startRequired learning "learner" "a1-de" (Just English) (Guided "things-one") >>= right
    extraAgain <- startRequired learning "learner" "a1-de" (Just Finnish) (Guided "things-one") >>= right
    assertEqual "Changing to an unsupported cue cannot prevent resuming an existing specialist lesson: run" extra extraAgain
    assertEqual "Changing to an unsupported cue cannot prevent resuming an existing specialist lesson: cue" "en" (runCueTag extraAgain)

-- Starts a lesson run through the store, skipping Service's course-order
-- checks. The progression tests below go through Service.
isolatedLesson :: Service.Learning -> LearnerId -> CompiledCourse -> Language -> LessonId -> IO Run
isolatedLesson learning learner course cue lesson = Service.withStore learning $ \conn -> do
    let rid = RunId (T.intercalate "/" [unLearnerId learner, unCourseId (courseId course), languageTag cue, unLessonId lesson])
    facts <- right =<< Store.loadFacts conn learner (courseId course)
    published <- maybe (assertFailure ("Unknown lesson " <> show lesson)) pure (findLesson course lesson)
    plan <- right (guidedPlan course cue facts published (AttemptSeed 17))
    right =<< Store.startRun "fixture-build" conn learner rid (courseId course) (Guided lesson) cue plan

checkAdvancement :: LoadedContent -> IO ()
checkAdvancement content = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    let learning = Service.Learning "fixture-build" db content
        store = Service.withStore learning
        finish learner rid = do
            (_,run,view) <- right =<< Service.loadRun learning learner rid
            let submit attempt response = right =<< submitAttempt learning learner (attemptId attempt) response
            case view of
                Service.RunFinished -> assertEqual "The guided lesson finishes normally" Completed (runStatus run)
                Service.Introduction _ -> do
                    entry <- case drop (runCursor run) (runPlan run) of e:_ -> pure e; _ -> fail "Missing word preparation"
                    _ <- right =<< Service.acknowledge learning learner rid (runCursor run) (entryStep entry)
                    finish learner rid
                Service.Exercise attempt -> do
                    case attemptData attempt of
                        MatchData (MatchBoard pairs _) -> forM_ pairs $ \(MatchPair key _ _) -> do
                            _ <- submit attempt (MatchChoice MatchLeft key)
                            _ <- submit attempt (MatchChoice MatchRight key)
                            pure ()
                        ProductionData ProductionCard{productionAnswers=answer:_} -> submit attempt (Answer answer) >> pure ()
                        CommunicationData (CommunicationCard _ material) -> submit attempt (if materialAssessment material == Study
                            then FinishStudy else Answer (partText (materialModel material))) >> pure ()
                        _ -> fail "Unexpected main-course task"
                    finish learner rid
    store (\conn -> right =<< Store.initialize conn "fixture-build")
    forM_ (Map.elems (loadedCourses content)) $ \course -> forM_ (NE.toList (courseCues course)) $ \cue -> do
        let cid = courseId course
            learner = LearnerId (unCourseId cid <> "-" <> languageTag cue)
        store (\conn -> SQL.execute conn "INSERT INTO learners VALUES (?,'now','now')" (SQL.Only learner))
        forM_ (courseLessons course) $ \lesson -> do
            before <- store (\conn -> Store.loadFacts conn learner cid) >>= right
            assertEqual "Each completed lesson leads to the next authored lesson" (Just lesson) ((snd <$> coursePosition course before))
            forM_ (drop 1 (dropWhile ((/= lessonId lesson) . lessonId) (courseLessons course))) $ \later -> do
                denied <- startRequired learning learner cid (Just cue) (Guided (lessonId later))
                void (left denied) -- Direct starts cannot skip later main-course lessons
            run <- right =<< startRequired learning learner cid (Just cue) (Guided (lessonId lesson))
            finish learner (runId run)
        after <- store (\conn -> Store.loadFacts conn learner cid) >>= right
        assertEqual "All supported routes can finish Learn without checks or optional activities: position" Nothing (coursePosition course after)
        assertEqual "All supported routes can finish Learn without checks or optional activities: placement" [] (placedUnits after)

startRequired :: Service.Learning -> LearnerId -> CourseId -> Maybe Language -> RunKind -> IO (Either Problem Run)
startRequired learning learner course cue kind = fmap (>>= maybe (Left (BrokenInvariant "Expected a nonempty session")) Right)
    (Service.start learning learner course cue kind)
