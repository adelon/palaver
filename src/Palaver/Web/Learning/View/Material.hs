module Palaver.Web.Learning.View.Material (communicationMaterial, renderMaterialPart) where

import Control.Monad (forM_, when, unless)
import Data.Text (Text)
import Lucid
import Palaver.Content.Communication.Material
import Palaver.Copy
import Palaver.Language (languageTag, Language)
import Palaver.Web.Html.Layout

communicationMaterial :: Language -> (Text -> Html ()) -> Bool -> Material -> Html ()
communicationMaterial cue play disclosed material = do
    div_ [class_ "communication-context"] $ do
        spokenPart "question" (materialPrompt material)
        forM_ (materialContext material) renderMaterialPart
    when disclosed $ section_ ([class_ (if study then "model-answer study-example" else "model-answer")] <> if study then [] else [tabindexAttr_ "-1",data_ "focus-after-swap" ""]) $ do
        unless study (h2_ (toHtml (uiText cue UiAnswer)))
        spokenPart "model" (materialModel material)
        forM_ (materialModelHelp material) $ \help -> details_ $ do
            summary_ (toHtml (uiText cue (if study then UiExplanation else UiAboutAnswer)))
            p_ (toHtml help)
    forM_ (materialHelp material) $ \help -> details_ [class_ "communication-help"] $ do
        summary_ (toHtml (uiText cue UiHelp))
        p_ (toHtml help)
  where
    study = materialAssessment material == Study
    spokenPart key part = div_ [class_ "spoken-expression"] $ do
        div_ [class_ "spoken-expression__text"] (renderMaterialPart part)
        play key

renderMaterialPart :: MaterialPart -> Html ()
renderMaterialPart (Prose text) = p_ (toHtml text)
renderMaterialPart (Uttered utterance) = do
    p_ [class_ "production-source",lang_ (languageTag (utteranceLanguage utterance))] (toHtml (utteranceText utterance))
    forM_ (utterancePronunciation utterance) (p_ [pinyinLang_] . toHtml)
