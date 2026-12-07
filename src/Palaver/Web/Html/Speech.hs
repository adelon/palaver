module Palaver.Web.Html.Speech (renderSpeechPartControl, renderSpeechForm) where

import Data.Text (Text)
import Control.Monad (forM_)
import Palaver.Types (AttemptId)
import Palaver.Web.Html.Layout (ariaLive_, roleAttr_)
import Palaver.Language (Language)
import Palaver.Copy
import Palaver.Web.Routes
import Lucid

renderSpeechPartControl :: Language -> AttemptId -> Text -> Text -> Text -> Html ()
renderSpeechPartControl cue attemptId csrf part = renderSpeechForm cue (routePath (AttemptSpeechRoute attemptId)) csrf [("part",part)] . toHtml

renderSpeechForm :: Language -> Text -> Text -> [(Text,Text)] -> Html () -> Html ()
renderSpeechForm cue endpoint csrf fields label =
    form_
        [ class_ "speech-control", method_ "post"
        , action_ endpoint
        , data_ "speech-form" ""
        , data_ "speech-preparing" (uiText cue UiSpeechPreparing)
        , data_ "speech-ready" (uiText cue UiSpeechReady)
        , data_ "speech-unavailable" (uiText cue UiSpeechUnavailable)
        ] $ do
            input_ [type_ "hidden", name_ "csrf", value_ csrf]
            forM_ fields $ \(key,value) -> input_ [type_ "hidden", name_ key, value_ value]
            button_ [type_ "submit", class_ "button button-secondary"] label
            span_ [roleAttr_ "status", ariaLive_ "polite", data_ "speech-status" ""] mempty
