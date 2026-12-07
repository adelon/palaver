module Palaver.Interaction.Material (interpretMaterial, interpretMaterials, stagePresentation, hintMaterials, extraHintMaterials, modelMaterials) where

import Data.List (nubBy)
import Palaver.Copy (DescriptionMessage (..))
import Palaver.Language (Language (German))
import Palaver.Interaction.Predication (expectedSlot, normalizeSlot, otherWitnesses, sentenceLink)
import Palaver.Interaction.Types

interpretMaterial :: GeneratedInteraction -> Material -> [MaterialBlock]
interpretMaterial generated material = case material of
    Prose message -> [LocalizedBlock "prose" message]
    TargetMeaning -> [block "meaning" (predicationMeaning p)]
    TargetSentence -> [block "model" (predicationSentence p)]
    TargetSlot slot -> [block (case slot of SubjectSlot -> "subject"; AdjectiveSlot -> "adjective") (expectedSlot p slot)]
    DictionaryCue -> [block "noun-cue" (predicationCue p)]
    OtherContextExamples -> concatMap witnessBlock distinct
  where
    p = interactionPredication generated
    block role text = MaterialBlock role text (Just (predicationExpr p))
    distinct = nubBy (\a b -> normalizeSlot (witnessAdjective a) == normalizeSlot (witnessAdjective b)) (otherWitnesses p)
    witnessBlock w = [MaterialBlock "comparison-cue" (witnessCue w) (Just (witnessExpr w)), MaterialBlock "comparison" (witnessSentence w) (Just (witnessExpr w))]

interpretMaterials :: GeneratedInteraction -> [Material] -> [MaterialBlock]
interpretMaterials generated = concatMap (interpretMaterial generated)

stagePresentation :: GeneratedInteraction -> [MaterialBlock]
stagePresentation generated = interpretMaterial generated TargetMeaning <>
    [MaterialBlock "frame" ("_____" <> sentenceLink (interactionPredication generated) <> "_____") Nothing]

slotHelp :: GeneratedInteraction -> RuleId -> [Material]
slotHelp generated rule = case rule of
    FillSubject -> [Prose (if german then DefiniteArticleHelp else DefiniteNounHelp)]
    FillAdjective -> [Prose (if german then PredicateBaseHelp else PredicateAgreementHelp)]
    CompleteSentence -> []
  where german = contextTargetLanguage (interactionContext generated) == German

extraHintMaterials :: RuleId -> [Material]
extraHintMaterials FillSubject = [DictionaryCue]
extraHintMaterials FillAdjective = [DictionaryCue,OtherContextExamples]
extraHintMaterials CompleteSentence = []

hintMaterials :: GeneratedInteraction -> RuleId -> HintLevel -> [Material]
hintMaterials generated rule level = slotHelp generated rule <> [m | level == HintTwo, m <- extraHintMaterials rule]

modelMaterials :: GeneratedInteraction -> RuleId -> [Material]
modelMaterials generated rule = slotHelp generated rule <> case rule of
    FillSubject -> [TargetSlot SubjectSlot]
    FillAdjective -> [TargetSlot AdjectiveSlot]
    CompleteSentence -> [TargetSentence]
