module StudySpeech (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit ((@?=), assertBool, assertEqual, assertFailure, testCase)
import TestSupport (right)
import Palaver.Language (Language (..))
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.Map.Strict qualified as Map
import Palaver.Speech.Export (speechInventory)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as T
import Data.Set qualified as Set
import Database.SQLite.Simple qualified as SQL
import Palaver.Content.Load
import Palaver.Db.Connection
import Palaver.Db.Session
import Palaver.Learning.Service qualified as Service
import Palaver.Learning.Store qualified as Store
import Palaver.Learning.Types
import Palaver.Speech.Client (createSpeechService)
import Network.Wai.Handler.Warp (testWithApplication)
import Palaver.Speech.Service
import Palaver.Web.Learning.App (mkApp)
import Network.HTTP.Types
import Network.Wai (requestHeaders, requestMethod, responseLBS)
import Network.Wai.Test

tests :: IO LoadedContent -> TestTree
tests published = testGroup "study speech"
    [ testCase "inventory includes spoken material" (published >>= checkInventory)
    , testCase "worker voice discovery" checkHealth
    , testCase "disclosure, worker request and navigation" (published >>= exercise)
    ]

checkHealth :: IO ()
checkHealth = do
    let reply status body = testWithApplication (pure (\_ send -> send (responseLBS status [] body))) $ \port ->
            fmap speechLanguages <$> createSpeechService (Just (SpeechConfig ("http://127.0.0.1:" <> show port) "fixture"))
        health = reply status200
        ready tags = "{\"schema_version\":1,\"ready\":true,\"languages\":" <> tags <> "}"
        padded size = "[\"en\"" <> BL.replicate size 32 <> "]"
        rejected label body = health body >>= \result -> case result of
            Left _ -> pure ()
            Right languages -> assertFailure (label <> " accepted with " <> show languages <> ": " <> show body)
        unsupported = Left "Error in $: Unsupported or unready speech worker"
    health (ready "[\"en\",\"cmn-Hans\",\"cmn-Latn-pinyin\",\"xx\"]") >>= (@?= Right (Set.fromList [English,Mandarin]))
    health (ready "[\"pt-BR\"]") >>= (@?= Right Set.empty)
    health (ready (padded 8000)) >>= (@?= Right (Set.singleton English))
    health (ready (padded 8193)) >>= (@?= Left "Speech response exceeds size limit")
    reply status500 (ready "[\"en\"]") >>= (@?= Left "Speech health request failed")
    forM_ [ready "[]",ready "[\"  \"]","{\"schema_version\":1,\"ready\":false,\"languages\":[\"en\"]}"
          ,"{\"schema_version\":2,\"ready\":true,\"languages\":[\"en\"]}"] $ \body ->
        health body >>= assertEqual ("unsupported worker reply " <> show body) unsupported
    rejected "a non-string language" (ready "[4]")
    forM_ ["{\"ready\":true,\"languages\":[\"en\"]}","{\"schema_version\":1,\"languages\":[\"en\"]}"
          ,"{\"schema_version\":1,\"ready\":true}"] (rejected "a reply with a missing field")

checkInventory :: LoadedContent -> IO ()
checkInventory content = do
    inventory <- right (speechInventory (Map.elems (loadedCourses content)))
    assertEqual "Speech export includes article-bearing study forms and spoken cues from other target courses" []
        (filter (`notElem` inventory) [(German,"der Fuchs"),(Swedish,"en räv"),(German,"Kommen Sie?"),(German,"Arbeitest du?"),(English,"Are you coming?"),(English,"Are you working?")])
    assertEqual "Explanatory prose does not enter the speech inventory" [] (filter (("Use familiar" `Text.isPrefixOf`) . snd) inventory)

exercise :: LoadedContent -> IO ()
exercise content =
    bracket (openAppDb (DatabasePath ":memory:")) closeAppDb $ \db -> do
        let learning = Service.Learning "fixture-build" db content
        withAppDb db $ \conn -> do
            right =<< Store.initialize conn "fixture-build"
            SQL.execute_ conn "INSERT INTO learners VALUES ('speaker','now','now'),('other','now','now')"
            insertSession conn "now" (StoredSession "speech-session" (CsrfToken "speech-csrf") "speaker")
            insertSession conn "now" (StoredSession "other-session" (CsrfToken "other-csrf") "other")
        calls <- newIORef []
        let wav = SpeechAudio "RIFFfixtureWAVE"
            speech = SpeechService (Set.singleton German) $ \text -> modifyIORef' calls (<> [text]) >> pure (Right wav)
            app = mkApp speech learning
            http application session method endpoint fields = runSession (srequest (SRequest
                (setPath defaultRequest{requestMethod=method,requestHeaders=
                    [(hCookie,"palaver_session=" <> T.encodeUtf8 session),(hContentType,"application/x-www-form-urlencoded")]}
                    (T.encodeUtf8 endpoint))
                (BL.fromStrict (renderSimpleQuery False [(T.encodeUtf8 key,T.encodeUtf8 value) | (key,value) <- fields])))) application
        run <- (right =<< Service.start learning "speaker" "a1-de" (Just English) (Guided "things-one"))
            >>= maybe (fail "Expected a study session") pure
        (_,_,view) <- right =<< Service.loadRun learning "speaker" (runId run)
        case view of
            Service.Introduction{} -> pure ()
            other -> assertFailure ("Fixture starts with a study card, got " <> show other)
        let endpoint = "/runs/" <> unRunId (runId run)
            stepAt :: Int -> IO Text
            stepAt position = maybe (fail "Missing fixture step") (pure . unStepId . entryStep) (entryAt run position)
        first <- stepAt 0
        future <- stepAt 1
        let fields = [("csrf","speech-csrf"),("position","0"),("step",first)]
            post = http app "speech-session" methodPost (endpoint <> "/speech")
        page <- http app "speech-session" methodGet endpoint []
        assertBool "Introduction includes an addressed Listen control" (T.encodeUtf8 ("action=\"" <> endpoint <> "/speech\"") `BS.isInfixOf` BL.toStrict (simpleBody page))
        audio <- post (fields <> [("text","client text must not be synthesized")])
        assertEqual "The endpoint returns the worker's status" status200 (simpleStatus audio)
        assertEqual "The endpoint returns the worker audio" (speechWav wav) (simpleBody audio)
        _ <- post fields
        recorded <- readIORef calls
        assertEqual "Speech uses the GF study form, including its article, on every request" (replicate 2 (SpeechText German "der Fuchs")) recorded
        unchanged <- right =<< Service.withStore learning (\conn -> Store.findRun "fixture-build" conn "speaker" (runId run))
        assertEqual "Listening never advances or grades a card" 0 (runCursor unchanged)
        futureAudio <- post [("csrf","speech-csrf"),("position","1"),("step",future)]
        assertEqual "A future introduction is not disclosed" status409 (simpleStatus futureAudio)
        wrongStep <- post [("csrf","speech-csrf"),("position","0"),("step",future)]
        assertEqual "Position and step identity must agree" status409 (simpleStatus wrongStep)
        wrongCsrf <- post [("csrf","wrong"),("position","0"),("step",first)]
        assertEqual "Audio requests require the session's CSRF token" status403 (simpleStatus wrongCsrf)
        other <- http app "other-session" methodPost (endpoint <> "/speech") [("csrf","other-csrf"),("position","0"),("step",first)]
        assertEqual "Another learner cannot listen to this run" status404 (simpleStatus other)
        hidden <- http (mkApp disabledSpeechService learning) "speech-session" methodGet endpoint []
        assertBool "Unsupported speech has no inactive control" (not ("data-speech-form" `BS.isInfixOf` BL.toStrict (simpleBody hidden)))
        disabled <- http (mkApp disabledSpeechService learning) "speech-session" methodPost (endpoint <> "/speech") fields
        assertEqual "Disabled speech cannot be requested directly" status503 (simpleStatus disabled)
        vocabularyAudio <- http app "speech-session" methodPost "/courses/a1-de/vocabulary/speech"
            [("csrf","speech-csrf"),("item","lexical:house_N")]
        simpleStatus vocabularyAudio @?= status200
        simpleBody vocabularyAudio @?= speechWav wav
        lookup hContentType (simpleHeaders vocabularyAudio) @?= Just "audio/wav"
        updatedCalls <- readIORef calls
        updatedCalls @?= recorded <> [SpeechText German "das Haus"]
        withAppDb db $ \conn -> do
            (SQL.query_ conn "SELECT COUNT(*) FROM review_schedules" :: IO [SQL.Only Int]) >>= (@?= [SQL.Only 0])
            (SQL.query_ conn "SELECT COUNT(*) FROM introductions" :: IO [SQL.Only Int]) >>= (@?= [SQL.Only 0])
        _ <- right =<< Service.acknowledge learning "speaker" (runId run) 0 (StepId first)
        stale <- post fields
        assertEqual "An old study control cannot address the next step" status409 (simpleStatus stale)
        after <- readIORef calls
        assertEqual "Rejected requests never reach the speech worker" updatedCalls after
        withAppDb db $ \conn -> do
            [SQL.Only count] <- SQL.query_ conn "SELECT COUNT(*) FROM review_events" :: IO [SQL.Only Int]
            assertEqual "Study audio has no review events" 0 count
