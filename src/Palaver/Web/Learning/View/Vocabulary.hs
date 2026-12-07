module Palaver.Web.Learning.View.Vocabulary (vocabularyPage) where

import Control.Monad (forM_, when, unless)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Palaver.Web.Html.Layout (pinyinLang_)
import Palaver.Content.Course
import Palaver.Content.Surface (promptSeparator)
import Palaver.Content.Vocabulary (vocabKey, PresentedItem(PresentedItem, presentedItem), StudyItem(itemStudyForm, itemPronunciation, itemIntent, itemId))
import Palaver.Copy
import Palaver.Language (languageTag, Language)
import Palaver.Learning.Plan
import Palaver.Learning.Types
import Palaver.Web.Html.Speech (renderSpeechForm)
import Palaver.Web.Learning.View.Controls (button, postForm)
import Palaver.Web.Learning.View.Navigation (courseHeading, sessionResumeText)
import Palaver.Web.Routes

vocabularyPage :: Set Language -> Text -> Language -> CompiledCourse -> LearnerFacts -> [Run] -> ReviewQueue -> [PresentedItem] -> Html ()
vocabularyPage supported csrf cue course facts runs available entries = section_ [class_ "vocabulary-view"] $ do
    courseHeading cue course UiVocabulary
    section_ [class_ "course-next",data_ "vocabulary-next" ""] $ case nextVocabularyAction course facts runs available of
        ResumeVocabulary run -> do
            h2_ (toHtml (label UiInProgress))
            p_ (toHtml (label (UiStepProgress (runCursor run + 1) (length (runPlan run)))))
            a_ [class_ "button",href_ (routePath (RunRoute (runId run)))] (toHtml (sessionResumeText cue run))
        ReviewVocabulary -> do
            h2_ (toHtml (label (if null (dueReviews queue) then UiReadyCards (length (firstReviews queue)) else UiDueReviews (length (dueReviews queue)))))
            start UiReviewWords
        LearnVocabulary -> do
            h2_ (toHtml (label UiNextWords))
            p_ [lang_ (courseTargetTag course),class_ "vocabulary-preview"] (toHtml (T.intercalate " · " (map itemStudyForm (nextVocabulary course facts))))
            start UiLearnWords
        VocabularyCaughtUp -> do
            h2_ (toHtml (label UiVocabularyCaughtUp))
            a_ [class_ "button",href_ (routePath (CourseRoute (courseId course)))] (toHtml (label UiBackToCourse))
    forM_ [(UiYourVocabulary,learning),(UiUpcoming,upcoming)] $ \(title,items) -> unless (null items) $
        details_ ([class_ "vocabulary-collection"] <> [open_ "" | title == UiYourVocabulary || null learning]) $ do
            summary_ $ do
                h2_ (toHtml (label title))
                span_ [class_ "muted"] (toHtml (T.pack (show (length items))))
            dl_ $ forM_ items $ \(PresentedItem item reference) -> div_ [class_ "vocabulary-entry",data_ "vocabulary-item" (vocabKey (itemId item))] $ do
                dt_ [lang_ (courseTargetTag course)] (toHtml (itemStudyForm item))
                dd_ [class_ "vocabulary-entry__meaning"] $ do
                    p_ [lang_ cueTag] (toHtml reference)
                    forM_ (itemPronunciation item) (p_ [pinyinLang_,class_ "muted"] . toHtml)
                    forM_ (Map.lookup cue (itemIntent item)) (p_ [class_ "muted"] . toHtml)
                when (Set.member (courseTarget course) supported) $
                    dd_ [class_ "vocabulary-entry__audio"] $
                        renderSpeechForm cue (routePath (VocabularySpeechRoute (courseId course))) csrf
                            [("item",vocabKey (itemId item))] $ do
                                toHtml (label UiListen)
                                span_ [class_ "visually-hidden",lang_ (courseTargetTag course)] (toHtml (promptSeparator cue <> itemStudyForm item))
  where
    cueTag = languageTag cue
    label = uiText cue
    queue = vocabularyReviews course available
    (learning,upcoming) = partition ((`Set.member` introducedItems facts) . itemId . presentedItem) entries
    start title = postForm csrf (routePath (VocabularyStartRoute (courseId course))) (button (label title))
