module Palaver.Web.Learning.View.Controls (hidden, button, postForm, exerciseForm, answerControl, ratingLabel) where

import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Exercise.Answer (answerCharacterLimit)
import FSRS.Types (Rating(..))
import Lucid
import Palaver.Copy
import Palaver.Language (Language, languageTag)
import Palaver.Web.Html.Layout

hidden :: Text -> Text -> Html ()
hidden key text = input_ [type_ "hidden",name_ key,value_ text]

button :: Text -> Html ()
button label = button_ [type_ "submit",class_ "button"] (toHtml label)

postForm :: Text -> Text -> Html () -> Html ()
postForm csrf endpoint content = form_ [method_ "post",action_ endpoint] (hidden "csrf" csrf >> content)
-- settle:0 disables htmx's attribute settling, which can restore an input's
-- old value before autofocus and leave the focused input showing it instead
-- of the value the server sent.
exerciseForm :: Text -> Text -> Html () -> Html ()
exerciseForm csrf endpoint content = form_ [method_ "post",action_ endpoint,hxPost_ endpoint,hxTarget_ "#exercise",hxSwap_ "outerHTML settle:0",hxSync_ "#exercise:drop"] (hidden "csrf" csrf >> content)

answerControl :: Language -> Language -> Text -> [Attributes] -> Html ()
answerControl cue target draft attributes = do
    label_ [class_ "production-label", for_ "production-answer"] (toHtml (languageName cue target))
    div_ [class_ "production-input-row"] $ do
        input_ ([id_ "production-answer", class_ "production-input", name_ "answer", type_ "text"
            , maxlength_ (decimal (2 * answerCharacterLimit)), pattern_ ("[\\s\\S]{0," <> decimal answerCharacterLimit <> "}")
            , title_ (uiText cue (UiAnswerLimit answerCharacterLimit)), autocomplete_ "off"
            , lang_ (languageTag target), value_ draft] <> attributes)
        button (uiText cue UiCheckAnswer)
  where decimal = T.pack . show

ratingLabel :: Language -> Rating -> Text
ratingLabel cue rating = uiText cue (case rating of Again -> UiAgain; Hard -> UiHard; Good -> UiGood; Easy -> UiEasy)
