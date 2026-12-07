module Main where

import Palaver.Language (Language, languageTag, requireLanguage)
import Control.Monad (forM, forM_, unless)
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Text.Lazy qualified as TL
import Palaver.Content.Communication
import Palaver.Content.Communication.Material
import Palaver.Content.Course
import Palaver.Content.Report (courseReport)
import Palaver.Content.Load
import Palaver.Content.Vocabulary

import Palaver.Exercise.Task
import Palaver.GF.Inventory
import Palaver.GF.Resources
import Palaver.Learning.Plan (exerciseContext, reviewTask)
import Palaver.Exercise.Live (initialExercise)
import Palaver.Types (AttemptId (..))
import Palaver.Learning.Types
import Palaver.Web.Learning.View.Exercise (attemptPanel)
import Palaver.Web.Learning.View.Material (renderMaterialPart)
import Palaver.Web.Learning.View.Reference (lessonHelpPanel)
import Lucid
import Palaver.Web.Html.Layout (pinyinLang_)
import Palaver.Version.Hash (hashBytesHex)
import Palaver.Web.Static (lookupStaticAsset, staticAssetPath)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
    args <- getArgs
    (content,rest) <- loadContentOptions args >>= either (die . T.unpack) pure
    let registry = loadedRegistry content
    grammar <- right (registryGrammar registry LearningGrammar)
    reports <- right (traverse courseReport (Map.elems (loadedCourses content)))
    case rest of
        [] -> do
            forM_ (Map.elems (loadedCourses content)) $ \course -> do
                T.putStrLn (unCourseId (courseId course) <> ": " <> T.pack (show (length (allLessons course))) <> " lessons, " <> T.pack (show (Map.size (courseReviews course))) <> " review cards")
                mapM_ (T.putStrLn . ("  warning: " <>)) (courseWarnings course)
        ["--preview",cid,cue,output] -> do
            course <- maybe (die "Unknown course") pure (Map.lookup (CourseId (T.pack cid)) (loadedCourses content))
            selected <- if cue == "all" then pure (NE.toList (courseCues course)) else pure <$> right (requireLanguage (T.pack cue))
            if all (courseSupportsCue course) selected then pure () else die "Unsupported preview cue locale"
            cssAsset <- lookupStaticAsset "palaver.css" >>= maybe (die "Missing stylesheet") pure
            css <- T.readFile (staticAssetPath cssAsset)
            document <- right (preview css course selected)
            T.writeFile output (TL.toStrict (renderText document))
        ["--json",output] -> do
            let entries = [object ["function" .= candidateFunction c,"category" .= candidateCategory c,"supported" .= candidateSupported c] | c <- inventory grammar]
                fields = ["inventory" .= entries,"courses" .= reports]
                revision = hashBytesHex (BL.toStrict (encode (object ("artifacts" .= artifactSemantics registry : fields))))
            BL.writeFile output (encode (object (["artifacts" .= artifactReport registry,"revision" .= revision] <> fields)))
        _ -> die "Usage: palaver-content-check [--pgf GRAMMAR FILE]... [--preview COURSE CUE|all OUTPUT.html | --json OUTPUT.json]"
  where right = either (die . T.unpack) pure

preview :: Text -> CompiledCourse -> [Language] -> Either Text (Html ())
preview css course locales = do
    lessons <- forM (allLessons course) $ \lesson -> do
        let supported = filter (`elem` lessonCuesFor course (lessonId lesson)) locales
        steps <- forM (NE.toList (lessonSteps lesson)) $ \(sid,step) -> case step of
            Task _ -> do
                prepared <- maybe (Left "Missing prepared task") Right (Map.lookup (lessonId lesson,sid) (courseTasks course))
                cards <- forM supported $ \cue -> (cue,) <$> realizeTask (courseTarget course) cue previewSeed prepared
                pure (h3_ (toHtml (unStepId sid)) >> cardRow (Guided (lessonId lesson)) (AuthoredStep sid Nothing) cards)
            Introduce ref -> do
                item <- maybe (Left "Missing vocabulary") Right (Map.lookup ref (courseVocabulary course))
                forms <- traverse (\cue -> (cue,) <$> referenceFor cue item) supported
                pure $ section_ $ do
                    h3_ "Introduction"
                    p_ [lang_ (courseTargetTag course)] (toHtml (itemStudyForm item))
                    forM_ (itemPronunciation item) (p_ [pinyinLang_] . toHtml)
                    forM_ forms $ \(cue,text) -> do
                        p_ [lang_ (languageTag cue)] (toHtml text)
                        forM_ (Map.lookup cue (itemIntent item)) (p_ [lang_ (languageTag cue)] . toHtml)
        pure $ if null supported then mempty else section_ $ do
            h2_ (toHtml (unLessonId (lessonId lesson)))
            forM_ supported $ \cue -> forM_ (courseIn cue course) $ \edition -> lessonHelpPanel cue edition (lessonId lesson) Nothing
            sequence_ steps
    reviews <- forM (Map.toAscList (courseReviews course)) $ \(key,spec) -> do
        let cues = filter (`elem` reviewCuesFor course spec) locales
            vocabulary = [VocabularyBinding key]
            bindings = case spec of
                MeaningReview{} -> vocabulary
                ArticleReview{} -> vocabulary
                HandwritingReview{} -> vocabulary
                ConstructionReview{constructionFamily,constructionCases} ->
                    [ConstructionBinding constructionFamily index | (index,_) <- zip [0..] constructionCases]
        forM bindings $ \binding -> do
            cards <- forM cues $ \cue -> (cue,) <$> reviewTask course cue previewSeed binding
            pure $ unless (null cards) $ section_ $ do
                h3_ (toHtml (cardKey key))
                forM_ (reviewGate spec) $ \gate -> p_ (toHtml ("Unlocked by lesson: " <> unLessonId gate))
                cardRow (ReviewOnly Nothing) (RecallCard binding) cards
    pure $ do
      doctype_
      html_ [lang_ "en"] $ do
        head_ $ do
            meta_ [charset_ "utf-8"]
            meta_ [name_ "viewport",content_ "width=device-width, initial-scale=1"]
            title_ "Palaver author preview"
            style_ ("body{font-family:system-ui;margin:2rem}.cards{display:flex;flex-wrap:wrap;gap:1rem}.cards>section{flex:1 1 22rem;min-width:0}iframe{width:100%;height:40rem;border:1px solid #ccc}dt{font-weight:bold}dd{margin-bottom:1rem}" :: Text)
        body_ $ main_ $ do
            h1_ (toHtml (unCourseId (courseId course) <> " · author preview"))
            p_ "Each card shows what the learner sees, with its forms disabled. Model answers and answer classifications are under each card's author diagnostics."
            sequence_ lessons
            h2_ "Review cards"
            sequence_ (concat reviews)
  where
    cardRow :: RunKind -> PlannedActivity -> [(Language,TaskData)] -> Html ()
    cardRow kind activity cards = div_ [class_ "cards"] $ forM_ cards $ \(cue,task) -> forM_ (courseIn cue course) $ \edition -> section_ $ do
        h4_ (toHtml (languageTag cue))
        let entry = PlanEntry activity previewSeed
            run = Run (RunId "author") "author" (courseId course) kind cue [entry] 0 Active
            attempt = Attempt (AttemptId "author") (runId run) 0 cue (initialExercise (exerciseContext course run entry) task) Nothing
            card :: Html ()
            card = do
              doctype_
              html_ [lang_ (languageTag cue)] $ do
                head_ $ do meta_ [charset_ "utf-8"]; style_ css
                body_ [class_ "exercise-page"] $ main_ [class_ "exercise-page-main"] (attemptPanel Set.empty "" edition run attempt Nothing)
        iframe_ [title_ (languageTag cue <> " learner card"),sandbox_ "",srcdoc_ (TL.toStrict (renderText card))] mempty
        details_ $ do
            summary_ "Author diagnostics and model"
            case task of
                CommunicationData (CommunicationCard selected material) -> do
                    dl_ $ do
                        dt_ "Selected case and objective"; dd_ $ pre_ (toHtml (encodeJson (communicationValue selected)))
                        dt_ "Variable words"; dd_ (toHtml (T.intercalate ", " (map vocabKey (communicationSlots selected))))
                        dt_ "Model"; dd_ (renderMaterialPart (materialModel material))
                        dt_ "Model explanation"; dd_ (toHtml (maybe "" id (materialModelHelp material)))
                    table_ $ do
                        caption_ (if materialAssessment material == MentalRecall then "Reference forms (self-rated recall)" else "Answer classifications")
                        thead_ $ tr_ $ do th_ "Candidate"; th_ "Classification"
                        tbody_ $ forM_ (Map.toAscList (materialAnswers material)) $ \(answer,classification) -> tr_ $ do
                            td_ [lang_ (courseTargetTag course)] (toHtml answer); td_ (toHtml (classificationText classification))
                _ -> pre_ (toHtml (encodeJson (taskDataValue task)))
