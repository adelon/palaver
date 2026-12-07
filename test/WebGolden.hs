module WebGolden (tests) where

import Data.ByteString qualified as BS
import Data.Char (isDigit)
import FixtureFormat (htmlFixture, jsonFixture)
import TestSupport (ErrorLog, loggedError, right, submitAttempt)
import Palaver.Language (Language (..))
import Control.Exception (bracket)
import Control.Monad (forM_, void, when)
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time (UTCTime (..), fromGregorian, addUTCTime)
import Database.SQLite.Simple qualified as SQL
import FSRS.Types (Rating (Good))
import Network.HTTP.Types (hContentType, hCookie, hLocation, Status, methodGet, methodPost, renderSimpleQuery, status200, status303, status400, status404, status409, status410, status413, status403, status500, status503)
import Network.Wai (requestHeaders, requestMethod, requestBodyLength, RequestBodyLength (..))
import Network.Wai.Test
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Load
import Palaver.Content.Vocabulary (lexical, vocabKey)
import Palaver.Db.Connection
import Palaver.Db.Session
import Palaver.Exercise.Production (ProductionCheck (NotChecked))
import Palaver.Exercise.Attempt (AttemptSeed (..))
import Palaver.Exercise.Writing
import Palaver.Exercise.Live
import Palaver.Exercise.Task
import Palaver.Interaction.Engine qualified as I
import Palaver.Interaction.Types qualified as I
import Palaver.Learning.Problem (Problem (BrokenInvariant))
import Palaver.Learning.Plan (resolveTask)
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Store qualified as Store
import Palaver.Learning.Task
import Palaver.Learning.Types
import Palaver.Script.Character (characterRef)
import Palaver.Speech.Service (disabledSpeechService)
import Palaver.Types (AttemptId (..))
import Palaver.Web.Routes
import Palaver.Web.Learning.App (mkApp)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (assertEqual, assertFailure, (@?=), assertBool, testCase)

tests :: IO LoadedContent -> ErrorLog -> TestTree
tests published errors = testGroup "web"
    [ testCase "archived owner and foreign links" $ withLearner published $ \learning -> do
        a <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        Service.withStore learning $ \db -> do
            void (Store.initialize db "replacement" >>= right)
            SQL.execute_ db "UPDATE runs SET course='retired',plan='invalid',cue='retired'"
            SQL.execute_ db "UPDATE attempts SET state='invalid',evidence=NULL"
        forM_ [(methodGet,"/runs/example-run"),(methodPost,"/runs/example-run/learn")
              ,(methodGet,url a),(methodPost,url a <> "/submit"),(methodPost,url a <> "/speech")
              ,(methodGet,url a <> "/interaction/trace")] $ \(method,path) -> do
            let fetch headers = runSession (request ((setPath defaultRequest (T.encodeUtf8 path)){requestMethod=method,requestHeaders=headers}))
                    (mkApp disabledSpeechService learning)
            own <- fetch [(hCookie,"palaver_session=example-session; palaver_learner_language=de")]
            simpleStatus own @?= status410
            assertBool "localized recovery link" ("<html lang=\"de\"" `T.isInfixOf` T.decodeUtf8 (BL.toStrict (simpleBody own))
                && "href=\"/\"" `T.isInfixOf` T.decodeUtf8 (BL.toStrict (simpleBody own)))
            foreignLink <- fetch []
            simpleStatus foreignLink @?= status404
    , testCase "vocabulary start, addressed continue and abandon" $ withLearner published $ \learning -> do
        run <- startAt learning (VocabularyStartRoute "a1-de") [] Vocabulary
        case runPlan run of
            PlanEntry (StudyWord step word) _ : _ -> do
                let rid = runId run
                postForm learning (RunContinueRoute rid) [("position","0"),("step",T.encodeUtf8 (unStepId step))] >>= redirectsTo (RunRoute rid)
                Service.withStore learning $ \db -> do
                    updated <- Store.findRun "fixture-build" db "reader" rid >>= right
                    runCursor updated @?= 1
                    SQL.query_ db "SELECT item,origin_run,origin_position FROM introductions" >>= (@?= [(vocabKey word,unRunId rid,0 :: Int)])
                postForm learning (RunAbandonRoute rid) [] >>= redirectsTo (CourseRoute "a1-de")
                Service.withStore learning (\db -> Store.findRun "fixture-build" db "reader" rid) >>= right >>= ((@?= Abandoned) . runStatus)
            _ -> assertFailure "Expected an addressed vocabulary introduction"
    , testGroup "practice and review starts"
        [ testCase label $ withLearner published $ \learning -> do
            returningProgress learning
            run <- startAt learning route fields kind
            case runPlan run of
                entry:_ -> entryCard entry @?= Just (MeaningRecall (lexical "Greeting_Phrase"))
                [] -> assertFailure "Expected the scheduled card first"
        | (label,route,fields,kind) <-
            [ ("mixed practice",PracticeStartRoute "a1-de",[],MixedPractice)
            , ("all cards",ReviewRoute "a1-de",[],ReviewOnly Nothing)
            , ("first-contact pool",ReviewRoute "a1-de",[("pool","first-contact")],ReviewOnly (Just "first-contact"))
            ] ]
    , testCase "leave the current unit-check position to learn its lesson" $ withLearner published $ \learning -> do
        check <- startAt learning (CheckStartRoute "a1-de" "first-contact") [] (UnitCheck "first-contact")
        case runPlan check of
            PlanEntry (CheckStep _ _ lesson _) _ : _ -> do
                teaching <- startAt learning (RunLearnRoute (runId check)) [("position","0")] (Guided lesson)
                runCursor teaching @?= 0
                Service.withStore learning (\db -> Store.findRun "fixture-build" db "reader" (runId check)) >>= right >>= ((@?= Abandoned) . runStatus)
            _ -> assertFailure "Expected an authored check step"
    , testGroup "raw answer bounds"
        [ testCase label $ withLearner published $ \learning -> do
            attempt <- begin learning
            let route = AttemptSubmitRoute (attemptId attempt)
            forM_ [T.replicate 600 "x", T.replicate 513 "𠮷", "x" <> T.replicate 512 " "] $ \raw -> do
                response <- rejected learning attempt status400 route [("answer",T.encodeUtf8 raw)]
                assertBool "localized length advice" ("Use at most 512 characters." `BS.isInfixOf` BL.toStrict (simpleBody response))
            postForm learning route [("answer",T.encodeUtf8 (T.replicate 256 "a𠮷"))] >>= (\r -> simpleStatus r @?= status303)
        | (label,begin) <- [("production",production),("typed communication",guided "a1-de" "cafe-bill" "bill-typed-recall")] ]
    , testCase "an article must be offered and an incorrect choice can be corrected" $ withLearner published $ \learning -> do
        attempt <- guided "a1-de" "things-one" "article:lexical:cat_N" learning
        let route = AttemptSubmitRoute (attemptId attempt)
        void (rejected learning attempt status400 route [("answer","ein")])
        forM_ ["das","die"] $ \choice -> postForm learning route [("answer",choice)] >>= (\r -> simpleStatus r @?= status303)
        saved <- Service.getAttempt learning "reader" (attemptId attempt) >>= right
        case saved of (_,_,done) -> fmap resultEvidence (attemptResult done) @?= Just GuidedPractice
    , testCase "recognition requires the literal offered value" $ withLearner published $ \learning -> do
        attempt <- guided "a1-fr" "address-coming" "recognize-familiar" learning
        let route = AttemptSubmitRoute (attemptId attempt)
            reload = Service.getAttempt learning "reader" (attemptId attempt)
        void (rejected learning attempt status400 route [("answer","familiar")])
        forM_ ["Respectful","Familiar"] $ \choice -> postForm learning route [("answer",choice)] >>= (\r -> simpleStatus r @?= status303)
        (_,_,done) <- reload >>= right
        fmap resultEvidence (attemptResult done) @?= Just (AutomaticResponse "Familiar" Achieved)
        Service.withStore learning $ \db -> SQL.execute db "UPDATE attempts SET submission=?, evidence=? WHERE attempt_id=?"
            (encodeJson (submissionValue (Answer "familiar")), encodeJson (completionValue (AutomaticResponse "familiar" Achieved)), unAttemptId (attemptId attempt))
        corrupted <- reload
        case corrupted of
            Left BrokenInvariant{} -> pure ()
            _ -> assertFailure "Reload accepted an unadvertised recognition choice"
    , testGroup "already disclosed communication"
        [ testCase step $ withLearner published $ \learning -> do
            attempt <- guided "a1-de" "cafe-bill" (StepId (T.pack step)) learning
            let route = AttemptRevealRoute (attemptId attempt)
            when needsReveal (postForm learning route [] >>= (\r -> simpleStatus r @?= status303))
            void (rejected learning attempt status409 route [])
        | (step,needsReveal) <- [("bill-study",False),("bill-typed-recall",True)] ]
    , testCase "description actions, disclosure and voice availability at routed endpoints" $ withLearner published $ \learning -> do
        routePath (LessonReferenceRoute "a/b" "two words") @?= "/courses/a%2Fb/reference/two%20words"
        let fetch method route fields = runSession (srequest (SRequest
                ((setPath defaultRequest (T.encodeUtf8 (routePath route))){requestMethod=method,
                 requestHeaders=[(hCookie,"palaver_session=example-session"),(hContentType,"application/x-www-form-urlencoded")]})
                (BL.fromStrict (renderSimpleQuery False fields)))) (mkApp disabledSpeechService learning)
            post route fields = fetch methodPost route (("csrf","example-csrf"):fields)
            redirect path response = do
                simpleStatus response @?= status303
                lookup hLocation (simpleHeaders response) @?= Just (T.encodeUtf8 path)
        css <- fetch methodGet (StaticRoute "palaver.css") []
        simpleStatus css @?= status200
        lookup hContentType (simpleHeaders css) @?= Just "text/css; charset=utf-8"
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        let aid = attemptId attempt
        hiddenModel <- post (AttemptSpeechRoute aid) [("part","model")]
        simpleStatus hiddenModel @?= status409
        post (InteractionActionRoute aid) [("stage","solve"),("revision","0"),("action","model.remaining")]
            >>= redirect (routePath (AttemptRoute aid))
        trace <- fetch methodGet (InteractionTraceRoute aid) []
        simpleStatus trace @?= status200
        assertBool "trace content type" (maybe False (BS.isPrefixOf "application/json") (lookup hContentType (simpleHeaders trace)))
        assertBool "trace contains the submitted demonstration" ("remaining-demonstrated" `BS.isInfixOf` BL.toStrict (simpleBody trace))
        post (InteractionFinishRoute aid) [] >>= redirect (routePath (RunRoute (attemptRun attempt)))
        disclosedModel <- post (AttemptSpeechRoute aid) [("part","model")]
        simpleStatus disclosedModel @?= status503
        assertBool "voice failure uses a full page" ("<html" `BS.isInfixOf` BL.toStrict (simpleBody disclosedModel))
    , testCase "description answers must be nonblank and malformed actions ask for a reload" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        let route = InteractionActionRoute (attemptId attempt)
            body response = BL.toStrict (simpleBody response)
        blank <- rejected learning attempt status400 route [("stage","solve"),("revision","0"),("action","submit.whole"),("whole","  ")]
        assertBool "a blank answer asks for an answer" ("Enter an answer." `BS.isInfixOf` body blank)
        malformed <- rejected learning attempt status400 route [("stage","solve"),("revision","0"),("action","hint.sentence.1")]
        assertBool "a malformed action asks for a reload" ("Reload and try again." `BS.isInfixOf` body malformed)
    , testCase "description commands to another exercise are bad input and its trace is missing" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-de" (Guided "first-contact") (AuthoredStep "match-greetings" Nothing)
        let aid = attemptId attempt
        void (rejected learning attempt status400 (InteractionActionRoute aid) [("stage","solve"),("revision","0"),("action","model.remaining")])
        void (rejected learning attempt status400 (InteractionFinishRoute aid) [])
        response <- runSession (request ((setPath defaultRequest (T.encodeUtf8 (routePath (InteractionTraceRoute aid))))
            {requestHeaders=[(hCookie,"palaver_session=example-session")]})) (mkApp disabledSpeechService learning)
        simpleStatus response @?= status404
    , testCase "a description answer over the field bound is bad input" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        void (rejected learning attempt status400 (InteractionActionRoute (attemptId attempt))
            [("stage","solve"),("revision","0"),("action","submit.whole"),("whole",BS.replicate 257 120)])
    , testCase "corrupt current state is an integrity failure" $ withLearner published $ \learning -> do
        a <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        Service.withStore learning $ \db -> SQL.execute_ db "UPDATE attempts SET state='{\"private-draft\":true}'"
        let path = T.encodeUtf8 (url a)
        response <- runSession (request ((setPath defaultRequest path){requestHeaders=[(hCookie,"palaver_session=example-session")]}))
            (mkApp disabledSpeechService learning)
        simpleStatus response @?= status500
        let body = T.decodeUtf8 (BL.toStrict (simpleBody response))
        assertBool "fault excludes stored content" (not ("private-draft" `T.isInfixOf` body))
        loggedReference errors body
    , testCase "enhanced exercise integrity errors carry a safe marked panel" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        Service.withStore learning $ \db -> SQL.execute_ db "UPDATE attempts SET state='private-broken-row'"
        let req = (setPath defaultRequest (T.encodeUtf8 (url attempt <> "/interaction/finish")))
                { requestMethod=methodPost,requestHeaders=[(hCookie,"palaver_session=example-session"),("HX-Request","true"),(hContentType,"application/x-www-form-urlencoded")] }
        response <- runSession (srequest (SRequest req "csrf=example-csrf")) (mkApp disabledSpeechService learning)
        simpleStatus response @?= status500
        lookup "X-Palaver-Htmx-Error" (simpleHeaders response) @?= Just "true"
        let html = T.decodeUtf8 (BL.toStrict (simpleBody response))
        forM_ ["id=\"exercise\"","role=\"alert\"","href=\"/\""] $ \marker -> assertBool ("safe panel contains " <> T.unpack marker) (marker `T.isInfixOf` html)
        assertBool "panel excludes stored content" (not ("private-broken-row" `T.isInfixOf` html))
        loggedReference errors html
    , testCase "form body limit covers known lengths and streamed chunks" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        forM_ [65536,65537] $ \size -> forM_ [KnownLength (fromIntegral size),ChunkedBody] $ \wireLength -> do
            let bytes = "csrf=" <> BS.replicate (size - 5) 97
                body = BL.fromChunks [BS.take 32768 bytes,BS.drop 32768 bytes]
                req = (setPath defaultRequest (T.encodeUtf8 (url attempt <> "/interaction/finish")))
                    { requestMethod=methodPost,requestBodyLength=wireLength
                    , requestHeaders=[(hCookie,"palaver_session=example-session"),("HX-Request","true"),(hContentType,"application/x-www-form-urlencoded")] }
            response <- runSession (srequest (SRequest req body)) (mkApp disabledSpeechService learning)
            simpleStatus response @?= if size == 65536 then status403 else status413
            lookup "X-Palaver-Htmx-Error" (simpleHeaders response) @?= Just "true"
            assertBool "the rejected request preserves a recoverable exercise panel" ("id=\"exercise\"" `BS.isInfixOf` BL.toStrict (simpleBody response))
    , testCase "description storage checks bytes before parsing the history" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        let readSaved = Service.withStore learning $ \db -> Store.findAttempt "fixture-build" (Service.resolveEntry learning) db "reader" (attemptId attempt)
            overwrite raw = Service.withStore learning $ \db -> SQL.execute db "UPDATE attempts SET state=?" (SQL.Only raw)
            emptyLog = "{\"records\":[]}"
        overwrite (T.justifyLeft 30000 ' ' emptyLog)
        readSaved >>= (@?= Right attempt)
        forM_ [T.justifyLeft 30001 ' ' emptyLog, T.replicate 7501 "🙂"] $ \raw -> do
            overwrite raw
            readSaved >>= (@?= Left (BrokenInvariant "Description state exceeds its stored byte limit"))
    , testCase "saved commands and evidence must agree with the addressed exercise" $
        withLearner published $ \learning -> do
            attempt <- open learning "a1-de" (Guided "first-contact") (AuthoredStep "match-greetings" Nothing)
            Service.withStore learning $ \db -> SQL.execute_ db
                "UPDATE attempts SET submission='{\"kind\":\"rating\",\"rating\":\"good\"}', evidence='{\"kind\":\"self-assessed\",\"rating\":\"good\",\"version\":1}'"
            result <- Service.getAttempt learning "reader" (attemptId attempt)
            case result of
                Left BrokenInvariant{} -> pure ()
                _ -> assertFailure "A guided match accepted a review rating"
    , testCase "frozen entries reproduce matching, story and construction tasks" $
        forM_ [("a1-de",Guided "first-contact",AuthoredStep "match-greetings" Nothing)
              ,("a1-fi",Guided "kukko-ja-kana",AuthoredStep "read" Nothing)
              ,("mandarin-writing",ReviewOnly Nothing,RecallCard (ConstructionBinding (ReviewFamilyId "possession-echo") 1))] $
            \(cid,kind,activity) -> withLearner published $ \learning -> do
                attempt <- open learning cid kind activity
                (course,run,reopened) <- Service.getAttempt learning "reader" (attemptId attempt) >>= right
                entry <- maybe (fail "Missing frozen entry") pure (entryAt run (attemptPosition reopened))
                resolveTask course run entry @?= Right (attemptData reopened)
    , testGroup "historical review events"
        [ goldenVsString label ("test/golden/review/" <> label <> ".json") $ withLearner published $ \learning -> do
            attempt <- begin learning
            perform learning attempt
            [SQL.Only event] <- Service.withStore learning $ \db -> SQL.query db
                "SELECT submission FROM review_events WHERE attempt_id=?" (SQL.Only (unAttemptId (attemptId attempt)))
            jsonFixture (BL.fromStrict (T.encodeUtf8 event))
        | (label,begin,perform) <-
            [ ("automatic",review article,submit (Answer "das"))
            , ("self-rating",review meaning,\l a -> reveal l a >> answer l a (SelfRate Good))
            , ("fallback",typedReview,\l a -> answer l a (Answer "my draft") >> reveal l a >> answer l a (SelfRate Good))
            , ("assisted",typedReview,\l a -> reveal l a >> answer l a FinishAssisted)
            , ("writing",\l -> open l "mandarin-writing" (ReviewOnly Nothing) (RecallCard (VocabularyBinding (HandwritingRecall (characterRef '不')))),
                \l a -> do
                    count <- maybe (fail "Invalid mistake count") pure (mistakeCount 3)
                    answer l a (WritingResult (WritingReport QuizCompleted count (RatedWriting Good))))
            ] ]
    , testCase "practice and skipped review generate no historical event" $ withLearner published $ \learning -> do
        practised <- open learning "a1-de" MixedPractice (PracticeStep "first-contact" "say-goodbye")
        correct <- case attemptData practised of
            ProductionData card | answer':_ <- productionAnswers card -> pure answer'
            other -> assertFailure ("Expected a production practice step, got " <> show other)
        answer learning practised (Answer correct)
        (_,_,done) <- Service.getAttempt learning "reader" (attemptId practised) >>= right
        assertEqual "a correct practice answer completes as unrated guided practice" (Just GuidedPractice) (resultEvidence <$> attemptResult done)
        Service.withStore learning $ \db -> do
            run <- Store.startRun "fixture-build" db "reader" (RunId "skip-review") "a1-de" (ReviewOnly Nothing) English
                [PlanEntry (RecallCard (ConstructionBinding (ReviewFamilyId "request-bill") 0)) (AttemptSeed 17)] >>= right
            void (Store.createAttempt "fixture-build" (Service.resolveEntry learning) db "reader" "skipped" (runId run) 0 >>= right)
        void (submitAttempt learning "reader" "skipped" FinishUnassessed >>= right)
        Service.withStore learning $ \db -> (SQL.query_ db "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]) >>= (@?= [SQL.Only 0])
    , testGroup "pages" [page returning label path | returning <- [False,True], (label,path) <- pages, label /= "reference" || not returning]
    , testCase "reference selection is independent of learner progress" $ withLearner published $ \learning -> do
        let overview = get learning False "/courses/a1-de/reference"
            selected = get learning False "/courses/a1-de/reference/first-contact"
            topic = "id=\"reference-first-contact\" data-lesson-reference=\"first-contact\" open"
        fresh <- overview
        specific <- selected
        assertBool "selected topic opens at its anchor" (topic `BS.isInfixOf` BL.toStrict specific && not (topic `BS.isInfixOf` BL.toStrict fresh))
        returningProgress learning
        overview >>= (@?= fresh)
        selected >>= (@?= specific)
    , testCase "eligible first reviews are distinguished from a scheduled due card" $ withLearner published $ \learning -> do
        introduceWords learning
        first <- get learning False "/courses/a1-de/vocabulary"
        assertBool "two unscheduled meaning cards" ("Ready for first review: 2" `BS.isInfixOf` BL.toStrict first)
        scheduleWord learning
        due <- get learning False "/courses/a1-de/vocabulary"
        assertBool "scheduled card takes precedence" ("Scheduled reviews due: 1" `BS.isInfixOf` BL.toStrict due)

    , golden "pages" "study-card" $ \learning -> do
        start learning "a1-de" Vocabulary (StudyWord "study-fox" (lexical "fox_N"))
        get learning False "/runs/example-run"
    , testGroup "exercise" panels
    , goldenVsString "description trace" "test/golden/description.json" $ withLearner published $ \learning -> do
        attempt <- open learning "a1-sv" (Guided "simple-descriptions") (AuthoredStep "red-house" Nothing)
        descriptionHistory learning attempt
        raw <- get learning False (url attempt <> "/interaction/trace")
        forM_ ["2025-01-05T00:00:00.000Z","2025-01-05T00:01:00.000Z","2025-01-05T00:02:00.000Z"] $ \at ->
            assertBool "literal UTC millisecond timestamp" (at `BS.isInfixOf` BL.toStrict raw)
        jsonFixture raw
    ]
  where
    pages = [("home","/"),("course","/courses/a1-de"),("vocabulary","/courses/a1-de/vocabulary")
            ,("practice","/courses/a1-de/practice"),("reference","/courses/a1-de/reference")]
    golden group label action = goldenVsString label ("test/golden/" <> group <> "/" <> label <> ".html") $
        htmlFixture <$> withLearner published action
    page returning label path = golden "pages" ((if returning then "returning-" else "fresh-") <> label) $ \learning -> do
        when returning (returningProgress learning)
        get learning False path
    typedReview = review (ConstructionBinding (ReviewFamilyId "request-bill") 0)
    article = VocabularyBinding (ArticleRecall (lexical "cat_N"))
    meaning = VocabularyBinding (MeaningRecall (lexical "fox_N"))
    description = guided "a1-sv" "simple-descriptions" "red-house"
    cloze = guided "a1-sv" "simple-descriptions" "cloze-cold-house"
    writing = guided "mandarin-writing" "phrasebook-writing" "write:cmn-hans.4e0d"
    production = guided "a1-de" "first-contact" "say-goodbye"
    review binding = (\learning -> open learning "a1-de" (ReviewOnly Nothing) (RecallCard binding))
    guided cid lesson sid learning = open learning cid (Guided lesson) (AuthoredStep sid Nothing)
    panel label begin prepare = golden "exercise" label $ \learning -> do
        attempt <- begin learning
        void (prepare learning attempt)
        normalizeId attempt <$> get learning True (url attempt)
    unchanged _ _ = pure ()
    submit value learning attempt = answer learning attempt value
    reveal learning attempt = void (Service.reveal learning "reader" (attemptId attempt) >>= right)
    panels =
        [ panel "matching" (guided "a1-de" "first-contact" "match-greetings") unchanged
        , panel "article" (review article) unchanged
        , panel "article-correct" (review article) (submit (Answer "die"))
        , panel "article-incorrect" (review article) (submit (Answer "das"))
        , panel "cloze" cloze unchanged
        , panel "cloze-completed" cloze (submit (Answer "kallt"))
        , panel "meaning" (review meaning) unchanged
        , panel "meaning-revealed" (review meaning) reveal
        , panel "meaning-rated" (review meaning) (\l a -> reveal l a >> answer l a (SelfRate Good))
        , panel "writing" writing unchanged
        , panel "writing-acknowledged" writing (\learning attempt -> do
            n <- maybe (fail "Invalid fixture count") pure (mistakeCount 3)
            submit (WritingResult (WritingReport QuizCompleted n GuidedWriting)) learning attempt)
        , panel "production" production unchanged
        , panel "production-revealed" production (\l a -> answer l a (Answer "<draft>") >> reveal l a)
        , panel "description" description unchanged
        , panel "description-completed" description (\l a -> descriptionHistory l a >> void (Service.finishInteraction l "reader" (attemptId a) >>= right))
        , panel "story" (guided "a1-fi" "kukko-ja-kana" "read") unchanged
        , panel "communication-study" (guided "a1-de" "cafe-bill" "bill-study") unchanged
        , panel "communication-recognition" (guided "a1-fr" "address-coming" "recognize-familiar") unchanged
        , panel "communication-completed" (guided "a1-fr" "address-coming" "recognize-familiar") (submit (Answer "Familiar"))
        , panel "construction-review" (\l -> do
            course <- right (Service.courseFor l "a1-de")
            case Map.lookup (ConstructionRecall (ReviewFamilyId "affirmative-reply")) (courseReviews course) of
                Just ConstructionReview{constructionFamily,constructionCases=_:_} -> review (ConstructionBinding constructionFamily 0) l
                _ -> fail "Missing affirmative-reply family") unchanged
        , panel "failed-unit-check" (\l -> do
            course <- right (Service.courseFor l "a1-de")
            exercises <- maybe (fail "Missing time check") pure (Map.lookup "time" (courseUnitChecks course))
            open l "a1-de" (UnitCheck "time") (CheckStep "time" 0 (checkLessonId (NE.head exercises)) []))
            (\l a -> case attemptData a of
                CommunicationData (CommunicationCard _ m) | (wrong:_) <- Map.keys (Map.filter (== Conflicting) (materialAnswers m)) -> answer l a (Answer wrong)
                _ -> fail "Missing conflicting answer for time check")
        , golden "pages" "resumed-exercise" $ \l -> do
            a <- production l
            answer l a (Answer "<draft>")
            normalizeId a <$> get l False "/runs/example-run"
        ]

returningProgress :: Service.Learning -> IO ()
returningProgress learning = introduceWords learning >> scheduleWord learning

introduceWords :: Service.Learning -> IO ()
introduceWords learning = Service.withStore learning $ \db -> do
    let rid = RunId "first-lesson"
        entries = [PlanEntry (StudyWord step (lexical word)) (AttemptSeed 17)
            | (step,word) <- [("first","Greeting_Phrase"),("second","Leaving_Phrase")]]
    void (Store.startRun "fixture-build" db "reader" rid "a1-de" (Guided "first-contact") English entries >>= right)
    forM_ (zip [0..] entries) $ \(index,entry) -> void (Store.acknowledge "fixture-build" db "reader" rid index (entryStep entry) >>= right)

scheduleWord :: Service.Learning -> IO ()
scheduleWord learning = Service.withStore learning $ \db -> do
    let rid = RunId "first-review"
        aid = "scheduled"
        resolve = Service.resolveEntry learning
        review = RecallCard (VocabularyBinding (MeaningRecall (lexical "Greeting_Phrase")))
        at = UTCTime (fromGregorian 2025 1 1) 0
        rating = SelfRate Good
    void (Store.startRun "fixture-build" db "reader" rid "a1-de" (ReviewOnly Nothing) English [PlanEntry review (AttemptSeed 17)] >>= right)
    void (Store.createAttempt "fixture-build" resolve db "reader" aid rid 0 >>= right)
    void (Store.modifyAttempt "fixture-build" resolve db "reader" aid revealState >>= right)
    void (Store.completeAttempt "fixture-build" resolve db "reader" at aid rating (evaluateSubmission NotChecked rating) >>= right)

withLearner :: IO LoadedContent -> (Service.Learning -> IO a) -> IO a
withLearner published action = bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
    content <- published
    withAppDb db $ \conn -> do
        right =<< Store.initialize conn "fixture-build"
        SQL.execute_ conn "INSERT INTO learners VALUES ('reader','now','now')"
        insertSession conn "now" (StoredSession "example-session" (CsrfToken "example-csrf") "reader")
    action (Service.Learning "fixture-build" db content)


start :: Service.Learning -> CourseId -> RunKind -> PlannedActivity -> IO ()
start learning cid kind activity = Service.withStore learning $ \conn ->
    void (Store.startRun "fixture-build" conn "reader" (RunId "example-run") cid kind English [PlanEntry activity (AttemptSeed 17)] >>= right)

open :: Service.Learning -> CourseId -> RunKind -> PlannedActivity -> IO Attempt
open learning cid kind activity = do
    start learning cid kind activity
    (_,_,view) <- Service.loadRun learning "reader" (RunId "example-run") >>= right
    case view of
        Service.Exercise a -> pure a
        _ -> fail "Expected exercise"

answer :: Service.Learning -> Attempt -> Submission -> IO ()
answer learning attempt value = void (submitAttempt learning "reader" (attemptId attempt) value >>= right)

descriptionHistory :: Service.Learning -> Attempt -> IO ()
descriptionHistory learning attempt = do
    let at = UTCTime (fromGregorian 2025 1 5) 0
        events = [I.SubmitSlot I.SubjectSlot "huset", I.RevealHint I.FillAdjective I.HintOne, I.DemonstrateRemaining]
        history = I.InteractionState [I.InteractionRecord (addUTCTime dt at) English event | (dt,event) <- zip [0,60,120] events]
    void $ Service.withStore learning $ \conn ->
        Store.modifyAttempt "fixture-build" (Service.resolveEntry learning) conn "reader" (attemptId attempt) (\a -> case attemptExercise a of
            DescriptionExercise generated _ -> DescriptionExercise generated <$> either (Left . BrokenInvariant) Right (I.replayInteraction generated history)
            _ -> Left (BrokenInvariant "Expected a description")) >>= right

-- The page shows a reference whose logged line names the failed request.
loggedReference :: ErrorLog -> Text -> IO ()
loggedReference errors page = case T.breakOn "error-" page of
    (_,rest) | Just digits <- T.stripPrefix "error-" rest, not (T.null (T.takeWhile isDigit digits)) -> do
        let reference = "error-" <> T.takeWhile isDigit digits
        fields <- loggedError errors reference
        assertEqual ("logged event for " <> T.unpack reference) (Just "palaver_error") (Map.lookup "event" fields)
        assertEqual ("logged label for " <> T.unpack reference) (Just "learning-request") (Map.lookup "label" fields)
    _ -> assertFailure "The failure page shows no error reference"

redirectsTo :: Route -> SResponse -> IO ()
redirectsTo route response = do
    simpleStatus response @?= status303
    lookup hLocation (simpleHeaders response) @?= Just (T.encodeUtf8 (routePath route))

startAt :: Service.Learning -> Route -> [(BS.ByteString,BS.ByteString)] -> RunKind -> IO Run
startAt learning route fields kind = do
    response <- postForm learning route fields
    simpleStatus response @?= status303
    current <- Service.withStore learning (\db -> Store.activeRun "fixture-build" db "reader" "a1-de" kind) >>= right
    run <- maybe (assertFailure ("Missing run " <> show kind)) pure current
    redirectsTo (RunRoute (runId run)) response
    pure run

postForm :: Service.Learning -> Route -> [(BS.ByteString,BS.ByteString)] -> IO SResponse
postForm learning route fields = runSession (srequest (SRequest req body)) (mkApp disabledSpeechService learning)
  where
    req = (setPath defaultRequest (T.encodeUtf8 (routePath route)))
        {requestMethod=methodPost,requestHeaders=[(hCookie,"palaver_session=example-session"),(hContentType,"application/x-www-form-urlencoded")]}
    body = BL.fromStrict (renderSimpleQuery False (("csrf","example-csrf"):fields))

rejected :: Service.Learning -> Attempt -> Status -> Route -> [(BS.ByteString,BS.ByteString)] -> IO SResponse
rejected learning attempt status route fields = do
    before <- snapshot
    response <- postForm learning route fields
    simpleStatus response @?= status
    snapshot >>= (@?= before)
    pure response
  where
    snapshot = Service.withStore learning $ \conn -> do
        saved <- Store.findAttempt "fixture-build" (Service.resolveEntry learning) conn "reader" (attemptId attempt) >>= right
        run <- Store.findRun "fixture-build" conn "reader" (attemptRun attempt) >>= right
        times <- Store.loadCourseActivity conn "reader" >>= right
        events <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
        pure (saved,run,times,events)

url :: Attempt -> Text
url a = "/attempts/" <> unAttemptId (attemptId a)

normalizeId :: Attempt -> BL.ByteString -> BL.ByteString
normalizeId a = BL.fromStrict . T.encodeUtf8 . T.replace (unAttemptId (attemptId a)) "example-attempt" . T.decodeUtf8 . BL.toStrict

get :: Service.Learning -> Bool -> Text -> IO BL.ByteString
get learning fragment path = do
    let headers = [(hCookie,"palaver_session=example-session")] <> [("HX-Request","true") | fragment]
    response <- runSession (request ((setPath defaultRequest (T.encodeUtf8 path)){requestHeaders=headers}))
        (mkApp disabledSpeechService learning)
    simpleStatus response @?= status200
    pure (simpleBody response)
