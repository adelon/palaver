module Palaver.Web.Html.Interaction (renderInteraction) where

import Control.Monad (forM_, unless, when)
import Data.List (find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Interaction.Predication (sentenceLink)
import Palaver.Interaction.Engine
import Palaver.Interaction.Json (ruleText)
import Palaver.Interaction.Material
import Palaver.Interaction.Types
import Palaver.Types
import Palaver.Web.InteractionAction
import Palaver.Web.Html.Layout (ariaDescribedby_, ariaLabel_, ariaLive_, hxPost_, hxIndicator_, hxSwap_, hxSync_, hxTarget_, roleAttr_, tabindexAttr_)
import Palaver.Language (Language, languageTag)
import Palaver.Content.Surface (promptSeparator, sentenceText)
import Palaver.Copy
import Palaver.Web.Routes
import Lucid
import Lucid.Base (makeAttributes)

renderInteraction :: AttemptId -> Text -> GeneratedInteraction -> Runtime -> Html ()
renderInteraction attemptId csrf generated runtime = div_ [lang_ cueTag] $ do
    p_ [id_ "interaction-prompt",class_ "production-source"] (toHtml (sentenceText cue (predicationMeaning p)))
    div_ [id_ "interaction-feedback",roleAttr_ "status",ariaLive_ "polite",tabindexAttr_ "-1"] $
        unless (ready runtime) $ case history of
            record : _ | isSubmission (recordEvent record) -> do
                renderMaterialBlocks cue target (runtimeFeedback runtime)
                when (CompleteSentence `elem` answerRules availability) $ case recordEvent record of
                    SubmitWhole (_,observation) | observation `elem` [WholeTimeLimit,WholeTreeLimit] ->
                        p_ (toHtml (label UiShorterAnswer))
                    SubmitWhole (_,WholeCheckUnavailable) -> p_ (toHtml (label UiRetryOrSolution))
                    SubmitWhole (_,WholeIncomplete) -> p_ (toHtml (label UiCompleteOrSolution))
                    SubmitWhole (_,observation) | observation `elem` [WholeUnrecognized,WholeOtherInterpretations] ->
                        p_ (toHtml (label UiRephraseOrSolution))
                    _ -> mempty
            _ -> mempty
    if ready runtime then do
        p_ [class_ "interaction-workbench",lang_ targetTag,tabindexAttr_ "-1",data_ "focus-after-swap" ""] (toHtml (sentenceText target (predicationSentence p)))
        p_ [class_ "interaction-summary"] (toHtml (label (if null (runtimeModels runtime) then UiCorrect else UiPractised)))
    else do
        form $ do
            when (CompleteSentence `elem` answerRules availability) $
                answerField CompleteSentence WholeField (label UiYourAnswer) latestWhole
            when (remainingAvailable availability) $ actionButton RemainingToken (label UiShowSolution) "button button-secondary"
        details_ ([class_ "interaction-steps"] <> [open_ "open" | any usesSteps events]) $ do
            summary_ (toHtml (label UiStepByStep))
            p_ [class_ "interaction-workbench",lang_ targetTag] $
                toHtml (confirmed SubjectSlot (predicationSubject p) <> sentenceLink p <> confirmed AdjectiveSlot (predicationAdjective p))
            forM_ [SubjectSlot,AdjectiveSlot] $ \slot -> do
                let rule = slotRule slot
                div_ [class_ "interaction-slot",roleAttr_ "group",ariaLabel_ (ruleLabel rule)] $ form $ do
                    when (rule `elem` answerRules availability) $
                        answerField rule (SlotField slot) (ruleLabel rule) (latestSlot slot)
                    ruleHelp rule
        forM_ (submissionLimit availability) $ \reason -> p_ [class_ "feedback"] $ do
            toHtml (label (case reason of CountExhausted -> UiSubmissionLimit maxSubmissions; BytesExhausted -> UiHistoryFull))
            unless (null (hintActions availability)) (toHtml (" " <> label UiRemainingHints))
    unless (null (runtimeHistory runtime)) $ details_ [class_ "interaction-history"] $ do
        summary_ (toHtml (label UiInteractionHistory))
        ol_ $ forM_ (zip (runtimeHistory runtime) (runtimeTrace runtime)) $ \(record,entry) -> li_ $ do
            case recordEvent record of
                SubmitSlot slot raw -> answerHistory (ruleLabel (slotRule slot)) raw
                SubmitWhole (raw, _) -> answerHistory (label UiWholeSentence) raw
                RevealHint rule _ -> toHtml (ruleLabel rule <> promptSeparator cue <> label UiHint)
                Demonstrate rule -> toHtml (ruleLabel rule <> promptSeparator cue <> label UiShowAnswer)
                DemonstrateRemaining -> toHtml (label UiShowSolution)
            unless (null (traceApplications entry)) $ span_ [class_ "muted"] $
                toHtml (" · " <> label (if all ((== Learner) . applicationActor) (traceApplications entry) then UiCorrect else UiPractised))
  where
    cue = contextLearnerLanguage (interactionContext generated)
    cueTag = languageTag cue
    target = contextTargetLanguage (interactionContext generated)
    targetTag = languageTag target
    label = uiText cue
    p = interactionPredication generated
    availability = availableActions generated runtime
    history = reverse (runtimeHistory runtime)
    events = map recordEvent history
    latestSlot slot = fromMaybe "" (listToMaybe [raw | SubmitSlot s raw <- events, s == slot])
    latestWhole = fromMaybe "" (listToMaybe [raw | SubmitWhole (raw, _) <- events])
    focusRule = case history of
        record : _ -> case recordEvent record of
            SubmitSlot slot _ -> availableSlot (slotRule slot)
            RevealHint rule _ -> availableSlot rule
            Demonstrate rule -> availableSlot rule
            _ -> CompleteSentence
        [] -> CompleteSentence
    availableSlot rule
        | rule `elem` answerRules availability = rule
        | otherwise = fromMaybe CompleteSentence (find (`elem` answerRules availability) [FillSubject,FillAdjective])
    confirmed slot text = if Set.member slot (runtimeWorkspace runtime) then text else "_____"
    usesSteps event = case event of
        SubmitSlot{} -> True
        RevealHint{} -> True
        Demonstrate{} -> True
        _ -> False
    form :: Html () -> Html ()
    form content = form_ [class_ "interaction-form",method_ "post",action_ route,hxPost_ route,hxTarget_ "#exercise",hxSwap_ "outerHTML settle:0",hxSync_ "#exercise:drop",hxIndicator_ "#exercise"] $ do
        input_ [type_ "hidden",name_ "csrf",value_ csrf]
        input_ [type_ "hidden",name_ "stage",value_ interactionStage]
        input_ [type_ "hidden",name_ "revision",value_ (T.pack (show (revision runtime)))]
        content
    route = routePath (InteractionActionRoute attemptId)
    answerField :: RuleId -> AnswerField -> Text -> Text -> Html ()
    answerField rule answer title draft = div_ [class_ "interaction-field"] $ do
        label_ [for_ ("interaction-" <> field)] (toHtml title)
        div_ [class_ "production-input-row"] $ do
            input_ ([id_ ("interaction-" <> field),type_ "text",class_ "production-input",name_ field,value_ draft,lang_ targetTag,autocomplete_ "off",spellcheck_ "false",ariaDescribedby_ ("interaction-prompt interaction-feedback" <> if rule == CompleteSentence then "" else " interaction-hint-" <> ruleText rule),makeAttributes "data-interaction-check" (actionTokenText action)]
                <> [makeAttributes "data-interaction-focus" "true" | focusRule == rule])
            actionButton action (label UiCheckAnswer) "button"
      where
        field = answerFieldName answer
        action = SubmitToken answer
    ruleLabel FillSubject = label UiSubject
    ruleLabel FillAdjective = label UiAdjective
    ruleLabel CompleteSentence = label UiWholeSentence
    ruleHelp :: RuleId -> Html ()
    ruleHelp rule = do
        div_ [class_ "interaction-help"] $ do
            forM_ (find ((== rule) . fst) (hintActions availability)) $ \(_,level) ->
                actionButton (HintToken rule level) (label (if level == HintOne then UiHint else UiAnotherHint)) "button button-secondary"
            when (rule `elem` modelRules availability) $ actionButton (ModelToken rule) (label UiShowAnswer) "button button-secondary"
        let hints = maybe [] (hintMaterials generated rule) (Map.lookup rule (runtimeHints runtime))
            models = if rule `elem` runtimeModels runtime then modelMaterials generated rule else []
        div_ [id_ ("interaction-hint-" <> ruleText rule)] $
            renderMaterialBlocks cue target (nub (interpretMaterials generated (hints <> models)))
    answerHistory title raw = do
        toHtml (title <> promptSeparator cue)
        span_ [lang_ targetTag] (toHtml raw)

actionButton :: ActionToken -> Text -> Text -> Html ()
actionButton action title css = button_ [type_ "submit",name_ "action",value_ (actionTokenText action),class_ css] (toHtml title)

renderMaterialBlocks :: Language -> Language -> [MaterialBlock] -> Html ()
renderMaterialBlocks cue target = mapM_ $ \block ->
    p_ ([class_ ("interaction-material interaction-material--" <> blockRole block)] <> [lang_ (languageTag target) | blockRole block `elem` ["model","subject","adjective","noun-cue","comparison-cue","comparison"]])
        (toHtml (if blockRole block `elem` ["model","comparison"] then sentenceText target (blockText cue block) else blockText cue block))
