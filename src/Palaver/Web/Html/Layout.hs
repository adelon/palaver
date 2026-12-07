module Palaver.Web.Html.Layout (
    renderPage, renderPageWithToolbar, renderExercisePage, hxPost_, hxTarget_, hxSwap_, hxSync_, hxIndicator_,
    ariaLive_, ariaLabel_, ariaDescribedby_, roleAttr_, tabindexAttr_, pinyinLang_,
) where

import Palaver.Web.Routes
import Data.Text (Text)
import Palaver.GF.Presentation (Presentation (MandarinPinyin), presentationTag)
import Palaver.Language (Language, languageTag)
import Palaver.Copy
import Lucid
import Lucid.Base (makeAttributes)

renderPage :: Language -> Text -> Html () -> Html ()
renderPage cue title = renderPageWithToolbar cue title mempty

renderPageWithToolbar :: Language -> Text -> Html () -> Html () -> Html ()
renderPageWithToolbar cue title toolbar body = do
    doctype_
    html_ [lang_ (languageTag cue)] $ do
      renderHead title
      body_ $ do
        a_ [class_ "skip-link",href_ "#main-content"] (toHtml (uiText cue UiSkipToContent))
        aside_ [class_ "app-sidebar"] $ nav_ [class_ "site-nav",ariaLabel_ (uiText cue UiPrimaryNavigation)] $
            a_ [href_ (routePath HomeRoute),class_ "site-nav__link"] (toHtml (uiText cue UiHome))
        div_ [class_ "app-content"] $ do
            toolbar
            main_ [id_ "main-content",class_ "page-main",lang_ (languageTag cue)] body

renderExercisePage :: Language -> Text -> Text -> Html () -> Html ()
renderExercisePage cue title exit body = do
    doctype_
    html_ [lang_ (languageTag cue)] $ do
        renderHead title
        body_ [class_ "exercise-page"] $ do
            a_ [class_ "skip-link",href_ "#main-content"] (toHtml (uiText cue UiSkipToContent))
            div_ [class_ "exercise-shell"] $ do
                header_ [class_ "exercise-header"] $ do
                    a_ [class_ "exercise-exit",href_ exit] (toHtml (uiText cue UiExit))
                    p_ [class_ "exercise-title"] (toHtml title)
                main_ [id_ "main-content",class_ "exercise-page-main"] body

renderHead :: Text -> Html ()
renderHead title = head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport",content_ "width=device-width, initial-scale=1"]
    meta_ [name_ "htmx-config",content_ "{\"includeIndicatorCSS\":false}"]
    title_ (toHtml (title <> " - Palaver"))
    link_ [rel_ "stylesheet",href_ (routePath (StaticRoute "palaver.css"))]
    mapM_ (\file -> script_ [src_ (routePath (StaticRoute file))] ("" :: Text)) ["htmx.min.js","palaver.js","hanzi-writer.js","palaver-script.js"]

hxPost_, hxTarget_, hxSwap_, hxSync_, hxIndicator_, ariaLive_, ariaLabel_, ariaDescribedby_, roleAttr_, tabindexAttr_ :: Text -> Attributes
hxPost_ = makeAttributes "hx-post"
hxTarget_ = makeAttributes "hx-target"
hxSwap_ = makeAttributes "hx-swap"
hxSync_ = makeAttributes "hx-sync"
hxIndicator_ = makeAttributes "hx-indicator"
ariaLive_ = makeAttributes "aria-live"
ariaLabel_ = makeAttributes "aria-label"
ariaDescribedby_ = makeAttributes "aria-describedby"
roleAttr_ = makeAttributes "role"
tabindexAttr_ = makeAttributes "tabindex"

pinyinLang_ :: Attributes
pinyinLang_ = lang_ (presentationTag MandarinPinyin)
