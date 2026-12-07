module Palaver.Web.Html.Story (renderStory) where

import Control.Monad (forM_, when, unless)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Content.Story
import Palaver.Exercise.Story
import Palaver.GF.Interlinear
import Palaver.Web.Html.Layout (ariaLabel_, ariaLive_, roleAttr_, tabindexAttr_)
import Palaver.Language (Language, languageTag)
import Palaver.Copy
import Lucid

-- Must not render a passage after the current one, or the glosses of an
-- unanswered question: either could give away an answer.
renderStory :: Language -> Story -> StoryState -> (Html () -> Html ()) -> (Int -> Html ()) -> Text -> Html ()
renderStory cue story state submit play nextUrl = div_ [class_ "story",lang_ cueTag] $ do
    h1_ (toHtml (storyTitle story))
    if storyFinished story state then do
        h2_ [id_ "exercise-feedback",tabindexAttr_ "-1",data_ "focus-after-swap" ""] (label UiStoryFinished)
        a_ [class_ "button",href_ nextUrl] (label UiContinue)
        transcript
    else do
        forM_ (storyBeatAt story current) $ \beat -> section_ [id_ "story-active-beat",class_ "story-beat story-beat--active"] $ do
            h2_ ([class_ "story-beat__heading",tabindexAttr_ "-1"] <> [data_ "focus-after-swap" "" | not retry]) (label (UiStoryProgress (current+1) total))
            if storyDisclosed story state current then do
                interlinear Nothing (beatUtterance beat)
                translation beat
                play current
                when (beatBlank beat /= Nothing) $ p_ [roleAttr_ "status",ariaLive_ "polite"] (label (if maybe False storyRevealed response then UiScriptRevealed else UiCorrect))
                action "continue" (button_ [type_ "submit",class_ "button",autofocus_] (label UiContinue))
            else forM_ (beatBlank beat) $ \blank -> do
                p_ (label UiStoryQuestion)
                p_ [class_ "story-translation"] (toHtml (utteranceNaturalTranslation (beatUtterance beat)))
                interlinear (Just (blankCell blank,uiText cue UiStoryBlank)) (beatUtterance beat)
                when retry $ p_ [id_ "exercise-feedback",class_ "feedback feedback--incorrect",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1",data_ "focus-after-swap" ""] (label UiClozeRetry)
                action "choose" $ fieldset_ [class_ "story-choices"] $ do
                    legend_ [class_ "visually-hidden"] (label UiClozeChoices)
                    div_ [class_ "story-choice-list"] $ forM_ (zip [1 :: Int ..] (blankChoices blank)) $ \(index,choice) -> do
                        let tried = maybe False (elem choice . storyTries) response
                        button_ [type_ "submit",name_ "answer",value_ choice,data_ "shortcut" (T.pack (show index)),lang_ target
                            ,class_ ("story-choice" <> if tried then " story-choice--tried" else "")] $ do
                                span_ [class_ "story-choice__surface"] (toHtml choice)
                                when tried $ span_ [class_ "visually-hidden",lang_ cueTag] $ " · " >> label UiIncorrect
                action "reveal" (button_ [type_ "submit",class_ "button button-secondary"] (label UiShowAnswer))
        when (current > 0) $ details_ $ do
            summary_ (label UiStoryTranscript)
            transcript
  where
    current = storyCursor state
    total = length (storyPassages story)
    cueTag = languageTag cue
    target = languageTag (utteranceTargetLanguage (beatUtterance (NE.head (storyPassages story))))
    response = Map.lookup current (storyResponses state)
    retry = maybe False (not . null . storyTries) response && not (storyDisclosed story state current)
    label :: UiMessage -> Html ()
    label = toHtml . uiText cue
    action :: Text -> Html () -> Html ()
    action name body = submit $ do
        input_ [type_ "hidden",name_ "beat",value_ (T.pack (show current))]
        input_ [type_ "hidden",name_ "story-action",value_ name]
        body
    translation :: StoryBeat -> Html ()
    translation beat = details_ [class_ "story-translation"] $ do
        summary_ (label UiStoryTranslation)
        p_ (toHtml (utteranceNaturalTranslation (beatUtterance beat)))
    transcript :: Html ()
    transcript = ol_ [class_ "story-transcript"] $ forM_ (take current (zip [0..] (NE.toList (storyPassages story)))) $ \(index,beat) -> li_ [class_ "story-beat"] $ do
        h2_ [class_ "story-beat__heading"] (label (UiStoryProgress (index+1) total))
        interlinear Nothing (beatUtterance beat)
        translation beat
        play index

interlinear :: Maybe (Int,Text) -> InterlinearUtterance -> Html ()
interlinear blank utterance = div_ [class_ ("interlinear-line" <> if blank == Nothing then "" else " interlinear-line--surface-only"),lang_ target] $
    forM_ (zip [0 :: Int ..] (NE.toList (utteranceCells utterance))) $ \(index,cell) ->
        case blank of
            Just (focus,name) | index == focus -> span_ [class_ "interlinear-cell"] $
                span_ [class_ "interlinear-cell__surface story-blank",ariaLabel_ name,lang_ cueTag] "_____"
            _ -> span_ [class_ (case cell of InterlinearPunctuation{} -> "interlinear-cell interlinear-cell--punctuation"; _ -> "interlinear-cell")] $ do
                span_ [class_ "interlinear-cell__surface"] (toHtml (cellSurface cell))
                when (blank == Nothing) $ case cell of
                    InterlinearPunctuation{} -> mempty
                    InterlinearLexicalWord _ _ lemma inherent forms morphemes -> do
                        forM_ morphemes (span_ [class_ "interlinear-cell__morphemes"] . toHtml)
                        span_ [class_ "interlinear-cell__gloss"] $ do
                            span_ [lang_ cueTag] (toHtml lemma)
                            case morphemes of
                                Nothing -> suffix (inherent <> concatMap (NE.toList . unGrammarTagGroup) forms)
                                Just _ -> do
                                    unless (null inherent) (span_ [lang_ "und"] (toHtml ("(" <> tags inherent <> ")")))
                                    forM_ forms (suffix . NE.toList . unGrammarTagGroup)
                    InterlinearGrammarWord surface forms -> do
                        when hasMorphemes (span_ [class_ "interlinear-cell__morphemes"] (toHtml surface))
                        span_ [class_ "interlinear-cell__gloss",lang_ "und"] (toHtml (T.intercalate "-" (map (tags . NE.toList . unGrammarTagGroup) (NE.toList forms))))
  where
    target = languageTag (utteranceTargetLanguage utterance)
    cueTag = languageTag (utteranceLearnerLanguage utterance)
    tags = T.intercalate "." . map unGrammarTag
    suffix :: [GrammarTag] -> Html ()
    suffix values = unless (null values) (span_ [lang_ "und"] (toHtml ("-" <> tags values)))
    hasMorphemes = any (\cell -> case cell of InterlinearLexicalWord{cellMorphemeText=Just _} -> True; _ -> False) (utteranceCells utterance)
