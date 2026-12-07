module Palaver.Web.Learning.View.Error (errorPage, errorPanel) where

import Control.Monad (forM_)
import Data.Text (Text)
import Lucid
import Palaver.Copy
import Palaver.Language (Language, languageTag)
import Palaver.Types (AttemptId)
import Palaver.Web.Html.Layout
import Palaver.Web.Routes

errorPage :: Language -> UiMessage -> Maybe Text -> Maybe AttemptId -> Html ()
errorPage cue message reference attempt = renderPage cue (uiText cue UiActionUnavailable) $ do
    h1_ (toHtml (uiText cue message))
    forM_ reference (p_ . toHtml)
    case attempt of
        Just aid -> a_ [href_ (routePath (AttemptRoute aid))] (toHtml (uiText cue UiReopenSession))
        Nothing -> homeLink cue

errorPanel :: Language -> UiMessage -> Maybe Text -> Html ()
errorPanel cue message reference = div_ [id_ "exercise",lang_ (languageTag cue)] $ do
    p_ [roleAttr_ "alert",tabindexAttr_ "-1",data_ "focus-after-swap" ""] $ do
        toHtml (uiText cue message)
        forM_ reference (toHtml . (" " <>))
    homeLink cue

homeLink :: Language -> Html ()
homeLink cue = a_ [href_ (routePath HomeRoute)] (toHtml (uiText cue UiHome))
