module Palaver.Speech.Plan (taskUtterances, disclosedSpeechParts, availableSpeechParts) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.List.NonEmpty qualified as NE
import Palaver.Content.Story
import Palaver.Exercise.Story
import Palaver.GF.Interlinear qualified as IL
import Palaver.Content.Communication.Material
import Palaver.Exercise.Task
import Palaver.Interaction.Types (predicationSentence)
import Palaver.Learning.Types
import Palaver.Exercise.Live
import Palaver.Speech.Service
import Palaver.Language (Language)

-- The client asks for audio by part name ("model", "beat:3"); the text always
-- comes from the resolved exercise, never from the request.
speechParts :: Language -> TaskData -> [(Text,SpeechText,Bool)]
speechParts language task = case task of
    StoryData story -> [("beat:" <> T.pack (show index),SpeechText (IL.utteranceTargetLanguage utterance) (IL.utteranceTargetText utterance),False)
        | (index,beat) <- zip [0 :: Int ..] (NE.toList (storyPassages story)),let utterance = beatUtterance beat]
    CommunicationData (CommunicationCard _ material) -> part "question" True (materialPrompt material) <> part "model" False (materialModel material)
    MeaningData card -> firstModel (meaningAnswers card)
    ProductionData card -> firstModel (productionAnswers card)
    ClozeData card -> model (T.unwords (filter (not . T.null) [precedingWords card,missingForm card,followingWords card]))
    ArticleData card -> model (correctArticle card <> " " <> articleNoun card)
    DescriptionData p -> model (predicationSentence p)
    MatchData{} -> []
    WritingData{} -> []
  where
    model text = [("model",SpeechText language text,False)]
    firstModel (answer:_) = model answer
    firstModel [] = []
    part key visible (Uttered u) = [(key,SpeechText (utteranceLanguage u) (utteranceText u),visible)]
    part _ _ Prose{} = []

taskUtterances :: Language -> TaskData -> [SpeechText]
taskUtterances language task = [speech | (_,speech,_) <- speechParts language task]

disclosedSpeechParts :: Language -> Attempt -> [(Text,SpeechText)]
disclosedSpeechParts target attempt = case attemptExercise attempt of
    StoryExercise story state ->
        [(part,speech) | (index,(part,speech,_)) <- zip [0..] parts, storyDisclosed story state index]
    exercise ->
        [(part,speech) | (part,speech,visible) <- parts, visible || completed || isDisclosed exercise]
  where
    parts = speechParts target (attemptData attempt)
    completed = attemptResult attempt /= Nothing

availableSpeechParts :: Set Language -> Language -> Attempt -> [(Text,SpeechText)]
availableSpeechParts languages target = filter ((`Set.member` languages) . speechLanguage . snd) . disclosedSpeechParts target
