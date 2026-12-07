module Palaver.Web.Learning.App (mkApp) where

import Palaver.Web.Routes
import Control.Exception (displayException)
import Palaver.Exception (trySynchronous)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Time (getCurrentTime)
import Palaver.Learning.Plan (reviewQueue, vocabularyItems, coursePosition, nextCourseAction, nextPracticeAction)
import Palaver.Speech.Plan (disclosedSpeechParts)
import Palaver.Speech.Service
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Palaver.Content.Course
import Palaver.Content.Load
import Palaver.Content.Vocabulary (itemStudyForm, presentItem)
import Palaver.Db.Session
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Store qualified as Store
import Palaver.Types (AttemptId (..))
import Palaver.Learning.Problem
import Palaver.Learning.Types
import Palaver.Types qualified as Types
import Palaver.Web.Html.Layout (renderPage, renderPageWithToolbar, renderExercisePage)
import Palaver.Interaction.Json (traceValue)
import Palaver.Exercise.Answer (answerCharacterLimit)
import Palaver.Web.Forms
import Palaver.Web.Learning.View.Course (coursePage)
import Palaver.Web.Learning.View.Error (errorPage, errorPanel)
import Palaver.Web.Learning.View.Exercise (attemptPanel)
import Palaver.Web.Learning.View.Home (homePage, preference)
import Palaver.Web.Learning.View.Navigation (sessionTitle, sessionHome)
import Palaver.Web.Learning.View.Practice (practicePage, emptyReview)
import Palaver.Web.Learning.View.Reference (referencePage, referenceFallback, hasReference)
import Palaver.Web.Learning.View.Session (stepPage)
import Palaver.Web.Learning.View.Vocabulary (vocabularyPage)
import Palaver.Copy (UiMessage (..), uiText)
import Palaver.Language (Language (English), languageTag, parseLanguage)
import Palaver.Web.ErrorLog (logErrorReference)
import Palaver.Web.Static
import Lucid
import Network.HTTP.Types
import Network.Wai (pathInfo, requestHeaders, mapResponseHeaders, responseFile)
import Web.Cookie (parseCookiesText)
import Web.Twain qualified as W

data Context = Context {learnerId :: Types.LearnerId, csrf :: Text, contextCue :: Language, responseHeaders :: [Header], fragment :: Bool, exerciseTarget :: Maybe AttemptId}

mkApp :: SpeechService -> Service.Learning -> W.Application
mkApp speech learning = foldr ($) (W.notFound (session (\context -> respondProblem context MissingResource)))
    [ W.withMaxBodySize 65536
    , security
    , W.get "/" $ session $ \context -> do
        (courses,activity) <- resultIO context $ Service.withStore learning $ \conn -> runExceptT $ (,)
            <$> traverse (\course -> (course,) <$> ExceptT (Store.loadFacts conn (learnerId context) (courseId course)))
                (filter (availableCourse context) (Map.elems (loadedCourses (Service.learningContent learning))))
            <*> ExceptT (Store.loadCourseActivity conn (learnerId context))
        send context (W.html (renderBS (renderPageWithToolbar (contextCue context) (contextText context UiHome)
            (preference (csrf context) (contextCue context))
            (homePage (contextCue context) activity courses))))
    , W.post "/preferences" $ session $ \context -> do
        fields <- postFields context
        language <- result context (preferenceLanguage fields)
        send context{responseHeaders = cookie languageCookieName (languageTag language) : responseHeaders context} (W.redirect303 (routePath HomeRoute))
    , W.get "/courses/:course" $ session $ \context -> do
        (course,_,facts,runs,available) <- loadCourseOverview context
        page context (courseTitle course) (coursePage (csrf context) (contextCue context) course facts runs available)
    , W.get "/courses/:course/vocabulary" $ session $ \context -> do
        (course,_,facts,runs,available) <- loadCourseOverview context
        entries <- result context (integrity (traverse (presentItem (contextCue context)) (vocabularyItems course)))
        page context (uiText (contextCue context) UiVocabulary) (vocabularyPage (speechLanguages speech) (csrf context) (contextCue context) course facts runs available entries)
    , W.post "/courses/:course/vocabulary/start" $ session $ \context -> do
        _ <- postFields context
        course <- resolveCourse context
        selected <- startCourse context course Vocabulary
        send context (W.redirect303 (maybe (routePath (VocabularyRoute (courseId course))) (routePath . RunRoute . runId) selected))
    , W.post "/courses/:course/vocabulary/speech" $ session $ \context -> do
        fields <- postFields context
        course <- resolveCourse context
        ref <- result context (vocabularyItem fields)
        item <- result context (maybe (Left MissingResource) Right (Map.lookup ref (courseVocabulary course)))
        let target = SpeechText (courseTarget course) (itemStudyForm item)
        speechResponse context target
    , W.post "/courses/:course/lessons/:lesson/start" $ session $ \context -> do
        _ <- postFields context
        course <- resolveCourse context
        lesson <- W.pathParam "lesson" >>= pathIdentity context parseLessonId
        run <- startCourse context course (Guided lesson)
            >>= result context . maybe (Left ActivityConflict) Right
        send context (W.redirect303 (routePath (RunRoute (runId run))))
    , W.post "/courses/:course/checks/:unit/start" $ session $ \context -> do
        _ <- postFields context
        course <- resolveCourse context
        unit <- W.pathParam "unit" >>= pathIdentity context parseUnitId
        run <- startCourse context course (UnitCheck unit)
            >>= result context . maybe (Left ActivityConflict) Right
        send context (W.redirect303 (routePath (RunRoute (runId run))))
    , W.post "/runs/:run/learn" $ runSession $ \context -> do
        fields <- postFields context
        rid <- RunId <$> W.pathParam "run"
        position <- result context (runPosition fields)
        run <- resultIO context (Service.learnFromCheck learning (learnerId context) rid position (Just (contextCue context)))
        send context (W.redirect303 (routePath (RunRoute (runId run))))
    , W.get "/courses/:course/practice" $ session $ \context -> do
        (course,cue,facts,runs,queue) <- loadCourseOverview context
        let savedReview = find ((== ReviewOnly Nothing) . runKind) runs
            action = nextPracticeAction course cue facts runs queue
        page context (uiText (contextCue context) UiPractice) (practicePage (csrf context) (contextCue context) course action savedReview queue)
    , W.post "/courses/:course/practice/start" $ session $ \context -> do
        _ <- postFields context
        course <- resolveCourse context
        selected <- startCourse context course MixedPractice
        send context (W.redirect303 (maybe (routePath (PracticeRoute (courseId course))) (routePath . RunRoute . runId) selected))
    , W.get "/courses/:course/reference" $ session $ \context -> do
        course <- resolveCourse context
        result context (integrity (referencePage (contextCue context) course Nothing)) >>= page context (contextText context UiReference)
    , W.get "/courses/:course/reference/:lesson" $ session $ \context -> do
        course <- resolveCourse context
        key <- W.pathParam "lesson" >>= pathIdentity context parseLessonId
        lesson <- result context (maybe (Left MissingResource) Right (findLesson course key))
        let cue = contextCue context
        unless (cue `elem` lessonCuesFor course key) (send context (W.redirect303 (routePath (ReferenceRoute (courseId course)))))
        body <- if hasReference cue course lesson
            then result context (integrity (referencePage cue course (Just key)))
            else pure (referenceFallback cue course)
        page context (contextText context UiReference) body
    , W.post "/courses/:course/review" $ session $ \context -> do
        fields <- postFields context
        course <- resolveCourse context
        pool <- result context (reviewPool fields)
        selected <- startCourse context course (ReviewOnly pool)
        case selected of
            Just run -> send context (W.redirect303 (routePath (RunRoute (runId run))))
            Nothing -> page context (contextText context UiReview) (emptyReview (contextCue context) course)
    , W.get "/runs/:run" $ runSession $ \context -> do
        rid <- RunId <$> W.pathParam "run"
        (course,run,view) <- resultIO context (Service.loadRun learning (learnerId context) rid)
        next <- case view of
            Service.RunFinished | runKind run /= Vocabulary -> resultIO context $ Service.withStore learning $ \conn -> runExceptT $ do
                (facts,runs) <- courseProgress conn context course
                pure (nextCourseAction runs <$> coursePosition course facts)
            _ -> pure Nothing
        let cue = runCue run
        send context (W.html (renderBS (renderExercisePage cue (sessionTitle cue course run) (sessionHome course run)
            (stepPage (speechLanguages speech) (csrf context) cue course run view next))))
    , W.post "/runs/:run/continue" $ runSession $ \context -> do
        fields <- postFields context
        rid <- RunId <$> W.pathParam "run"
        (position,step) <- result context (addressedStep fields)
        _ <- resultIO context (Service.acknowledge learning (learnerId context) rid position step)
        send context (W.redirect303 (routePath (RunRoute rid)))
    , W.post "/runs/:run/speech" $ runSession $ \context -> do
        fields <- postFields context
        rid <- RunId <$> W.pathParam "run"
        (position,step) <- result context (addressedStep fields)
        target <- resultIO context (Service.introductionSpeech learning (learnerId context) rid position step)
        speechResponse context target
    , W.post "/runs/:run/abandon" $ runSession $ \context -> do
        _ <- postFields context
        rid <- RunId <$> W.pathParam "run"
        run <- resultIO context (Service.withStore learning (\conn -> Store.findRun (Service.learningRevision learning) conn (learnerId context) rid))
        liftIO (Service.withStore learning (\conn -> Store.abandonRun (Service.learningRevision learning) conn (learnerId context) rid))
        send context (W.redirect303 (routePath (CourseRoute (runCourseId run))))
    , W.get "/attempts/:attempt" $ attemptSession attemptResponse
    , W.post "/attempts/:attempt/reveal" $ exerciseSession $ \context -> do
        _ <- postFields context
        aid <- AttemptId <$> W.pathParam "attempt"
        outcome <- liftIO (Service.reveal learning (learnerId context) aid)
        result context outcome >>= committedResponse context
    , W.post "/attempts/:attempt/submit" $ exerciseSession $ \context -> do
        fields <- postFields context
        aid <- AttemptId <$> W.pathParam "attempt"
        (course,run,attempt) <- resultIO context (Service.getAttempt learning (learnerId context) aid)
        submission <- result context (decodeSubmission fields run attempt)
        outcome <- liftIO (Service.submitFrom learning (learnerId context) course attempt submission)
        case outcome of
            Right finished | fmap resultEvidence (attemptResult finished) `elem` [Just Studied,Just AssistedPractice] ->
                send context (W.redirect303 (routePath (RunRoute (runId run))))
            Left problem -> respondProblem context problem
            Right updated -> afterPost context updated (renderAttempt context course run updated)
    , W.post "/attempts/:attempt/interaction/action" $ exerciseSession $ \context -> do
        fields <- postFields context
        aid <- AttemptId <$> W.pathParam "attempt"
        (revision, command) <- result context (decodeInteractionForm fields)
        outcome <- liftIO (Service.interactionAction learning (learnerId context) aid revision command)
        result context outcome >>= committedResponse context
    , W.post "/attempts/:attempt/interaction/finish" $ exerciseSession $ \context -> do
        _ <- postFields context
        aid <- AttemptId <$> W.pathParam "attempt"
        outcome <- liftIO (Service.finishInteraction learning (learnerId context) aid)
        case outcome of
            Right completed -> send context (W.redirect303 (routePath (RunRoute (attemptRun completed))))
            Left problem -> respondProblem context problem
    , W.get "/attempts/:attempt/interaction/trace" $ attemptSession $ \context -> do
        aid <- AttemptId <$> W.pathParam "attempt"
        (_,_,attempt) <- resultIO context (Service.getAttempt learning (learnerId context) aid)
        (generated,runtime) <- either (const (respondProblem context MissingResource)) pure (Service.requestedInteraction attempt)
        send context (W.json (traceValue generated runtime))
    , W.post "/attempts/:attempt/speech" $ attemptSession $ \context -> do
        fields <- postFields context
        aid <- AttemptId <$> W.pathParam "attempt"
        (course,_,attempt) <- resultIO context (Service.getAttempt learning (learnerId context) aid)
        let part = speechPart fields
        target <- result context (maybe (Left ActivityConflict) Right (lookup part (disclosedSpeechParts (courseTarget course) attempt)))
        speechResponse context target
    , W.get "/static/:asset" $ do
        asset <- W.pathParam "asset"
        found <- liftIO (lookupStaticAsset asset)
        case found of Nothing -> W.next; Just file -> W.send (responseFile status200 (staticAssetHeaders file) (staticAssetPath file) Nothing)
    ]
  where
    sessionCookieName = "palaver_session"
    languageCookieName = "palaver_learner_language"
    cookie :: Text -> Text -> Header
    cookie key value = ("Set-Cookie", T.encodeUtf8 (key <> "=" <> value <> "; Path=/; Max-Age=31536000; HttpOnly; SameSite=Lax"))
    session :: (Context -> W.ResponderM a) -> W.ResponderM a
    session = sessionWith Nothing Nothing
    runSession = withAddress (\key -> sessionWith (Just (Store.RunActivity (RunId key))) Nothing)
    attemptSession = withAddress (\key -> sessionWith (Just (Store.AttemptActivity (AttemptId key))) Nothing)
    exerciseSession = withAddress (\key -> sessionWith (Just (Store.AttemptActivity (AttemptId key))) (Just (AttemptId key)))
    -- The matching route owns the second path segment. Twain's parameter
    -- accessors all read the body, even when asking only for a path or cookie.
    withAddress addressed handler = do
        request <- W.request
        case pathInfo request of
            _:key:_ -> addressed key handler
            _ -> W.next
    sessionWith activity target handler = do
        request <- W.request
        let cookies = concatMap (parseCookiesText . snd) (filter ((== hCookie) . fst) (requestHeaders request))
        let requested = Types.SessionId <$> lookup sessionCookieName cookies
            preferred = maybe English id (lookup languageCookieName cookies >>= parseLanguage)
            enhanced = lookup "HX-Request" (requestHeaders request) == Just "true"
        opened <- liftIO $ trySynchronous $ Service.withStore learning (\conn -> getOrCreateSession conn requested)
        stored <- case opened of
            Left err -> failure preferred [] enhanced target Nothing (BrokenInvariant (T.pack (displayException err)))
            Right value -> pure value
        let context = Context (storedSessionLearnerId stored) (unCsrfToken (storedCsrfToken stored))
                preferred [cookie sessionCookieName (Types.unSessionId (storedSessionId stored))] enhanced target
        case activity of
          Nothing -> handler context
          Just ref -> do
            access <- resultIO context $ fmap Right $ Service.withStore learning $ \conn -> Store.activityAccess (Service.learningRevision learning) conn (learnerId context) ref
            case access of
                Store.CurrentActivity cue -> handler context{contextCue=cue}
                Store.InvalidActivityCue -> respondProblem context (BrokenInvariant "Invalid current run cue")
                Store.ArchivedActivity -> respondProblem context EndedActivity
                Store.MissingActivity -> respondProblem context MissingResource
    loadCourseOverview context = do
        course <- resolveCourse context
        let cue = contextCue context
        resultIO context $ Service.withStore learning $ \conn -> runExceptT $ do
            (facts,runs) <- courseProgress conn context course
            times <- ExceptT (Store.loadReviewDueTimes conn (learnerId context) (courseId course))
            now <- liftIO getCurrentTime
            pure (course,cue,facts,runs,reviewQueue now course cue facts Nothing times)
    courseProgress conn context course = (,)
        <$> ExceptT (Store.loadFacts conn (learnerId context) (courseId course))
        <*> ExceptT (Store.activeRuns (Service.learningRevision learning) conn (learnerId context) (courseId course))
    availableCourse context course = courseSupportsCue course (contextCue context)
    resolveCourse context = do
        course <- W.pathParam "course" >>= pathIdentity context parseCourseId >>= result context . Service.courseFor learning
        maybe (send context (W.redirect303 (routePath HomeRoute))) pure (courseIn (contextCue context) course)
    pathIdentity context parse value = result context (either (const (Left MissingResource)) Right (parse value))
    startCourse context course kind = resultIO context $
        Service.start learning (learnerId context) (courseId course) (Just (contextCue context)) kind
    speechResponse context target = do
        unless (Set.member (speechLanguage target) (speechLanguages speech)) (respondProblem context UnavailableSpeech)
        audio <- liftIO (synthesizeSpeech speech target)
        case audio of
            Left _ -> respondProblem context UnavailableSpeech
            Right wav -> send context (W.raw status200 [("Content-Type","audio/wav")] (speechWav wav))
    attemptResponse context = do
        aid <- AttemptId <$> W.pathParam "attempt"
        (course,run,attempt) <- resultIO context (Service.getAttempt learning (learnerId context) aid)
        renderAttempt context course run attempt
    committedResponse context attempt = afterPost context attempt $ do
        (course,run) <- resultIO context (Service.runForAttempt learning (learnerId context) attempt)
        renderAttempt context course run attempt
    afterPost context attempt enhanced
        | fragment context = enhanced
        | otherwise = send context (W.redirect303 (routePath (AttemptRoute (attemptId attempt))))
    renderAttempt context course run attempt = do
        let panel = attemptPanel (speechLanguages speech) (csrf context) course run attempt Nothing
        let cue = attemptCue attempt
        send context (W.html (renderBS (if fragment context then panel else renderExercisePage cue (sessionTitle cue course run) (sessionHome course run) panel)))
    contextText context = uiText (contextCue context)
    page context title body = send context (W.html (renderBS (renderPage (contextCue context) title body)))
    postFields context = authenticatedBody (csrf context) >>= result context
    resultIO context action = do
        checked <- liftIO (trySynchronous action)
        result context (either (Left . BrokenInvariant . T.pack . displayException) id checked)
    result context = either (respondProblem context) pure
    respondProblem :: Context -> Problem -> W.ResponderM a
    respondProblem context = failure (contextCue context) (responseHeaders context) (fragment context) (exerciseTarget context)
        (Just (\aid -> do
            checked <- liftIO (trySynchronous (Service.getAttempt learning (learnerId context) aid))
            pure $ case checked of
                Left err -> Left (BrokenInvariant (T.pack (displayException err)))
                Right found -> fmap (\(course,run,attempt) message ->
                    attemptPanel (speechLanguages speech) (csrf context) course run attempt (Just message)) found))
    failure :: Language -> [Header] -> Bool -> Maybe AttemptId
        -> Maybe (AttemptId -> W.ResponderM (Either Problem (UiMessage -> Html ()))) -> Problem -> W.ResponderM a
    failure cue headers enhanced target loadPanel problem = do
        let (status,message) = case problem of
                DescriptionAnswerTooLong -> (status400,UiShorterAnswer)
                AnswerExceedsRoom -> (status409,UiShorterAnswer)
                MissingAnswer -> (status400,UiEmptyAnswer)
                AnswerTooLong -> (status400,UiAnswerLimit answerCharacterLimit)
                BodyTooLarge -> (status413,UiBodyTooLarge)
                BadInput -> (status400,UiReloadPage)
                BadCsrf -> (status403,UiReloadPage)
                MissingResource -> (status404,UiPageNotFound)
                ActivityConflict -> (status409,UiStalePage)
                EndedActivity -> (status410,UiSessionEnded)
                BrokenInvariant{} -> (status500,UiActionUnavailable)
                UnavailableSpeech -> (status503,UiSpeechUnavailable)
        let canRetry = case problem of
                MissingResource -> False
                EndedActivity -> False
                BrokenInvariant{} -> False
                UnavailableSpeech -> False
                _ -> True
        reference <- case problem of
            BrokenInvariant detail -> Just <$> liftIO (logErrorReference "learning-request" [("detail",detail)])
            _ -> pure Nothing
        let replacement = errorPanel cue message reference
            marked panel = sendHeaders headers (W.withHeader ("X-Palaver-Htmx-Error","true") (W.status status (W.html (renderBS panel))))
        case target of
            Just aid | enhanced -> case loadPanel of
                Just load | canRetry -> do
                    loaded <- load aid
                    case loaded of
                        Right panel -> marked (panel message)
                        Left err -> failure cue headers enhanced target Nothing err
                _ -> marked replacement
            _ -> sendHeaders headers (W.status status (W.html (renderBS (errorPage cue message reference (if canRetry then target else Nothing)))))
    send context = sendHeaders (responseHeaders context)
    sendHeaders headers response = W.send (foldr W.withHeader response (headers <> [("Cache-Control","no-store, private"),("Vary","Cookie, HX-Request")]))
security :: W.Middleware
security app request respond = app request (respond . mapResponseHeaders (headers <>))
  where headers = [("X-Frame-Options","DENY"),("X-Content-Type-Options","nosniff"),("Referrer-Policy","no-referrer"),
            ("Content-Security-Policy","default-src 'self'; script-src 'self'; style-src 'self'; media-src 'self' blob:; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'")]
