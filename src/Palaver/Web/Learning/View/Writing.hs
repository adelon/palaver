module Palaver.Web.Learning.View.Writing (scriptAttr, writingPanel) where

import Control.Monad (forM_)
import Data.Text (Text)
import FSRS.Types (Rating(..))
import Lucid
import Lucid.Base (makeAttributes)
import Palaver.Copy
import Palaver.Exercise.Task (WritingCard (..))
import Palaver.Exercise.Writing (completionTag, outcomeTag, WritingOutcome(AnswerRevealed, QuizCompleted))
import Palaver.Language (Language)
import Palaver.Learning.Rating (ratingText)
import Palaver.Types (AttemptId(..))
import Palaver.Web.Html.Layout
import Palaver.Web.Learning.View.Controls (hidden, ratingLabel)
import Palaver.Web.Routes

scriptAttr :: Text -> Text -> Attributes
scriptAttr key = makeAttributes ("data-script-" <> key)

writingPanel :: Language -> Text -> AttemptId -> WritingCard -> Bool -> Html ()
writingPanel cue csrf aid card reviewed =
    div_ ([class_ "script-practice"] <> map (uncurry scriptAttr)
        [("attempt",unAttemptId aid),("asset",routePath (StaticRoute "hanzi-phrasebook.json")),("character",character),("quiz-outcome",outcomeTag QuizCompleted),("reveal-outcome",outcomeTag AnswerRevealed),("authored",if reviewed then "false" else "true"),
         ("loading",label UiScriptLoading),("load-error",label UiScriptLoadError),("conflict",label UiActionUnavailable),
         ("save-error",label UiScriptSaveError),("saving",label UiScriptSaving),("quiz-label",label UiScriptCompleted),("reveal-label",label UiScriptRevealed),("mistakes-label",label (UiScriptMistakes CountPlaceholder))]) $ do
        h1_ (toHtml (label UiWriting))
        p_ [class_ "script-practice__meaning"] (toHtml prompt)
        p_ [class_ "script-practice__pinyin",pinyinLang_] (toHtml pinyin)
        p_ (toHtml (label (UiWriteCharacter position count)))
        noscript_ (toHtml (label UiScriptRequiresJs))
        div_ [class_ "script-practice__interactive",scriptAttr "interactive" "",hidden_ "hidden"] $ do
            p_ [id_ "script-instruction"] (toHtml (label (if reviewed then UiScriptRecall else UiScriptTrace)))
            div_ [class_ "script-practice__cell",scriptAttr "cell" "",roleAttr_ "img",ariaLabel_ (label UiWritingArea),ariaDescribedby_ "script-instruction"] mempty
            p_ [scriptAttr "status" "",roleAttr_ "status",ariaLive_ "polite"] mempty
            button_ [type_ "button",class_ "button",scriptAttr "load-retry" "",hidden_ "hidden"] (toHtml (label UiTryAgain))
            button_ [type_ "button",class_ "button button-secondary",scriptAttr "reveal" "",disabled_ "disabled"] (toHtml (label UiShowAnswer))
            div_ [scriptAttr "ready" "",hidden_ "hidden"] $ do
                p_ [scriptAttr "summary" "",roleAttr_ "status",tabindexAttr_ "-1"] mempty
                form_ [method_ "post",action_ (routePath (AttemptSubmitRoute aid)),hxPost_ (routePath (AttemptSubmitRoute aid)),hxTarget_ "#exercise",hxSwap_ "outerHTML",hxSync_ "#exercise:drop",scriptAttr "form" ""] $ do
                    hidden "csrf" csrf
                    hidden "outcome" ""
                    hidden "totalMistakes" ""
                    hidden "completion" (completionTag reviewed)
                    if not reviewed then button_ [type_ "submit",class_ "button",scriptAttr "choice" ""] (toHtml (label UiContinue)) else do
                        hidden "rating" ""
                        fieldset_ $ do
                            legend_ (toHtml (label UiScriptRecallRating))
                            forM_ [Again,Hard,Good,Easy] $ \rating -> button_ [type_ "submit",class_ "button button-secondary",scriptAttr "choice" (ratingText rating)] (toHtml (ratingLabel cue rating))
                    button_ [type_ "submit",class_ "button",scriptAttr "retry" "",hidden_ "hidden"] (toHtml (label UiTryAgain))
                p_ [scriptAttr "save-status" "",roleAttr_ "status",ariaLive_ "polite"] mempty
                a_ [href_ (routePath (AttemptRoute aid)),scriptAttr "reconcile" "",hidden_ "hidden"] (toHtml (label UiScriptReconcile))
  where
    label = uiText cue
    WritingCard{scriptPrompt=prompt,scriptPronunciation=pinyin,scriptCharacter=character,scriptPosition=position,scriptCount=count} = card
