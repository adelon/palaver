module Palaver.Content.Communication.Everyday (
    prepareEveryday, everydayModel, questionIn, formatUtterance,
) where

import Palaver.GF.Presentation (Presentation (..))
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Everyday.Copy
import Palaver.Content.Surface (questionText)
import Palaver.Language (Language (..))
import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Palaver.Content.Communication.Material
import Palaver.GF.Resources


prepareEveryday :: Registry -> Language -> Language -> EverydayCase -> Assessment -> Either Text Material
prepareEveryday registry target cue selected assessment = do
    unless (assessment `elem` [Study,TypedRecall,MentalRecall]) (Left "Everyday tasks use study or recall")
    case selected of
        GiveLocation place (Near landmark) -> unless (place /= landmark) (Left "A place cannot locate itself")
        _ -> pure ()
    let (cueExpression, cuePunctuation) = resolveCue forms
    prompt <- case cuePunctuation of
        Nothing -> Prose <$> preparedSurface registry (request (Natural cue) cueExpression)
        Just punctuation -> Uttered <$> everydayUtterance registry punctuation cue cueExpression
    model <- everydayModel registry target forms
    context <- traverse (fmap Uttered . everydayUtterance registry Question target) (contextQuestions forms)
    classified <- concat <$> traverse (\(expression,classification) -> map (,classification) <$> preparedReferences registry (request (Natural target) expression)) (answerForms forms)
    let promptCopy = promptFor cue selected
        modelHelp = case selected of
            ExpressPreference{} | target == Czech -> Just (czechPreferenceHelp cue)
            _ -> Nothing
        alternative = case selected of
            GiveName{} -> nameSentenceFeedback cue
            GiveOrigin{} -> placeSentenceFeedback cue
            GiveResidence{} -> placeSentenceFeedback cue
            SpeakLanguage{} -> languageSentenceFeedback cue
            _ -> personalSentenceFeedback cue
        normalization = answerNormalization forms target
        extraFeedback = [(AppropriateAlternative,AuthoredFeedback alternative) | any ((== AppropriateAlternative) . snd) classified]
        feedback = Map.fromList ([(Achieved,Acknowledgement cue),(Conflicting,AuthoredFeedback (conflictFeedback promptCopy))] <> extraFeedback)
    policy <- answerPolicy normalization classified feedback
    pure Material
        { materialInstruction = promptInstruction promptCopy, materialPrompt = prompt
        , materialContext = context, materialHelp = Nothing, materialModel = Uttered model
        , materialModelHelp = modelHelp, materialAssessment = assessment
        , materialPolicy = policy
        , materialChoices = []
        }
  where
    forms = caseForms selected

everydayModel :: Registry -> Language -> EverydayForms -> Either Text Utterance
everydayModel registry language forms = everydayUtterance registry (modelPunctuation forms) language (modelForm forms)

questionIn :: Punctuation -> Language -> Bool
questionIn Plain _ = False
questionIn Question _ = True
questionIn FinnishQuestion language = language == Finnish

everydayUtterance :: Registry -> Punctuation -> Language -> Text -> Either Text Utterance
everydayUtterance registry punctuation language expression = do
    surface <- preparedSurface registry (request (Natural language) expression)
    pinyin <- if language == Mandarin then Just <$> preparedSurface registry (request MandarinPinyin expression) else pure Nothing
    let display = formatUtterance (questionIn punctuation language)
    pure (Utterance language (display (Natural language) surface) (display MandarinPinyin <$> pinyin))

formatUtterance :: Bool -> Presentation -> Text -> Text
formatUtterance True presentation = questionText presentation
formatUtterance False _ = id
