module Palaver.Content.Communication.Response (
    ResponseSchema (..), ResponseCase (..), ReplyPolarity (..), ResponseObjective (..), schemaText,
    responseSlots, responseRequests, prepareResponse, validateResponse, responseCaseValue,
) where

import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language (..))
import Control.Monad (unless, when)
import Data.Aeson
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Palaver.Content.Surface (questionText)
import Palaver.Content.Communication.Material
import Palaver.Content.Vocabulary
import Palaver.GF.Resources

data ResponseSchema = Possession | Membership | Property
    deriving stock (Eq, Ord, Show)
data ResponseCase = ResponseCase ResponseSchema Text
    deriving stock (Eq, Ord, Show)
data ReplyPolarity = Affirmative | Negative deriving stock (Eq, Ord, Show)
data ResponseObjective = ShortEcho | ContextualReply ReplyPolarity
    deriving stock (Eq, Ord, Show)

responseTree :: ResponseCase -> Text
responseTree (ResponseCase schema item) = schemaText schema <> " " <> item
schemaText :: ResponseSchema -> Text
schemaText Possession = "Possession"
schemaText Membership = "Membership"
schemaText Property = "Property"
responseSlots :: ResponseObjective -> ResponseCase -> [VocabId]
responseSlots ContextualReply{} _ = []
responseSlots ShortEcho (ResponseCase _ item) = [lexical item]

responseRequests :: Language -> [Language] -> ResponseObjective -> ResponseCase -> Set GrammarRequest
responseRequests target cues objective selected = Set.fromList $ case objective of
    ContextualReply polarity -> concat
        [[request (Natural language) projection] <> [request MandarinPinyin projection | language == Mandarin]
        | (language,projection) <- [(language,projection) | language <- target:cues,projection <- ["Ask",shortProjection polarity]]
            <> [(target,projection) | projection <- ["ShortPositive","ShortNegative","FullPositive","FullNegative"]]]
    ShortEcho -> [request (Natural target) projection | projection <- ["Ask","ShortPositive","FullPositive","FullNegative"]]
        <> [request (Natural language) "Ask" | language <- cues]
        <> [request MandarinPinyin projection | target == Mandarin, projection <- ["Ask","ShortPositive","FullPositive","FullNegative"]]
        <> [GrammarRequest ResponseGrammar (Natural target) item | ResponseCase Property item <- [selected]]
  where request language projection = GrammarRequest ResponseGrammar language (projection <> " (" <> responseTree selected <> ")")

prepareResponse :: Registry -> Language -> Language -> ResponseObjective -> ResponseCase -> Assessment -> Either Text Material
prepareResponse registry target cue objective selected@(ResponseCase schema _) assessment = do
    unless (assessment `elem` [Study,MentalRecall,TypedRecall]) (Left "Response tasks support study and recall")
    case objective of
        ContextualReply polarity -> do
            unless (selected == ResponseCase Possession "book_N")
                (Left "Everyday replies support only the book possession question, with study or recall")
            meaning <- utterance cue (shortProjection polarity)
            let normalization = if target == Mandarin then HanResponse else FoldedWords
                selectedProjection positive negative = if polarity == Affirmative then positive else negative
                copy = replyCopy cue
            classified <- classifiedForms
                [(selectedProjection "ShortPositive" "ShortNegative",Achieved)
                ,(selectedProjection "FullPositive" "FullNegative",Achieved)
                ,(selectedProjection "ShortNegative" "ShortPositive",Conflicting)
                ,(selectedProjection "FullNegative" "FullPositive",Conflicting)]
            policy <- answerPolicy normalization classified
                (Map.fromList [(Achieved,Acknowledgement cue),(Conflicting,AuthoredFeedback (oppositeReply copy))])
            let instruction = selectedProjection (positiveInstruction copy) (negativeInstruction copy)
            reply (shortProjection polarity) instruction (utteranceText meaning) policy
        ShortEcho -> do
            unless (target == Mandarin && cue == English) (Left "Unsupported short-echo presentation")
            classified <- classifiedForms
                [("ShortPositive",Achieved),("FullPositive",AppropriateAlternative),("FullNegative",Conflicting)]
            -- A bare adjective is also a possible reply, but the lesson asks
            -- for the usual positive pattern with 很, so it's an alternative.
            bare <- case selected of
                ResponseCase Property item -> preparedReferences registry (GrammarRequest ResponseGrammar (Natural target) item)
                _ -> pure []
            policy <- answerPolicy HanResponse (classified <> [(answer,AppropriateAlternative) | answer <- bare]) (Map.fromList
                [(Achieved,AuthoredFeedback "You used the requested short reply.")
                ,(AppropriateAlternative,AuthoredFeedback "This is an appropriate positive reply, but it does not use the form requested here.")
                ,(Conflicting,AuthoredFeedback "This isn't the positive reply asked for.")])
            let instruction = case schema of
                    Possession -> "Reply positively with the verb meaning ‘have’ only."
                    Membership -> "Reply positively with the verb meaning ‘be’ only."
                    Property -> "Reply positively with 很 + adjective, without a subject."
                help = case schema of
                    Property -> "These replies use 很 + adjective. 很 need not mean ‘very’ here. A bare adjective can also answer in context, but this exercise practises the pattern with 很."
                    _ -> "One common way to answer is to repeat the verb from the question. A full positive reply is appropriate too, but this exercise asks for the verb alone."
            reply "ShortPositive" instruction help policy
  where
    reply projection instruction help policy = do
        question <- utterance target "Ask"
        translation <- utterance cue "Ask"
        model <- utterance target projection
        pure Material
            { materialInstruction = instruction, materialPrompt = Uttered question
            , materialContext = [Uttered translation], materialHelp = Nothing
            , materialModel = Uttered model, materialModelHelp = Just help
            , materialAssessment = assessment, materialPolicy = policy, materialChoices = []
            }
    request language projection = GrammarRequest ResponseGrammar language (projection <> " (" <> responseTree selected <> ")")
    classifiedForms projections = fmap concat $ traverse (\(projection,classification) ->
        map (,classification) <$> preparedReferences registry (request (Natural target) projection)) projections
    utterance language projection = do
        surface <- preparedSurface registry (request (Natural language) projection)
        pinyin <- if language == Mandarin then Just <$> preparedSurface registry (request MandarinPinyin projection) else Right Nothing
        let question presentation = if projection == "Ask" then questionText presentation else id
        pure (Utterance language (question (Natural language) surface) (question MandarinPinyin <$> pinyin))

validateResponse :: Material -> Either Text ()
validateResponse material = do
    when (Map.null (materialAnswers material)) (Left "Response policy is empty")
    case (materialPrompt material, materialContext material) of
        (Uttered _, _ : _) -> Right ()
        _ -> Left "Replies need their question and translated context"

shortProjection :: ReplyPolarity -> Text
shortProjection Affirmative = "ShortPositive"
shortProjection Negative = "ShortNegative"

data ReplyCopy = ReplyCopy { positiveInstruction :: Text, negativeInstruction :: Text, oppositeReply :: Text }

replyCopy :: Language -> ReplyCopy
replyCopy cue = case cue of
    German -> ReplyCopy "Antworte mit Ja." "Antworte mit Nein." "Das ist die gegenteilige Antwort."
    Swedish -> ReplyCopy "Svara ja." "Svara nej." "Det här är det motsatta svaret."
    Finnish -> ReplyCopy "Vastaa myöntävästi." "Vastaa kieltävästi." "Tämä vastaus tarkoittaa päinvastaista."
    Czech -> ReplyCopy "Odpovězte kladně." "Odpovězte záporně." "Tato odpověď znamená opak."
    Mandarin -> ReplyCopy "肯定地回答。" "否定地回答。" "这个回答表达了相反的意思。"
    French -> ReplyCopy "Répondez oui." "Répondez non." "Cette réponse exprime le contraire."
    English -> ReplyCopy "Answer yes." "Answer no." "This gives the opposite answer."

responseCaseValue :: ResponseCase -> Value
responseCaseValue (ResponseCase schema item) = object ["schema" .= schemaText schema,"item" .= item]
