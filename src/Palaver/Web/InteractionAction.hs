module Palaver.Web.InteractionAction (
    interactionStage, AnswerField (..), answerFields, answerFieldName, ActionToken (..), actionTokens, actionTokenText, parseActionToken,
) where

import Data.Text (Text)
import Palaver.Interaction.Json (ruleText, slotText)
import Palaver.Interaction.Types (HintLevel (..), RuleId, SlotId, slotRule)
import Palaver.Types.Code (parseCodeFrom)

interactionStage :: Text
interactionStage = "solve"

data AnswerField = SlotField SlotId | WholeField
    deriving stock (Eq, Show)

answerFields :: [AnswerField]
answerFields = map SlotField [minBound .. maxBound] <> [WholeField]

answerFieldName :: AnswerField -> Text
answerFieldName (SlotField slot) = slotText slot
answerFieldName WholeField = "whole"

-- The pressed button names the command. A submission's answer arrives in its
-- own field, so a token never carries learner text.
data ActionToken = SubmitToken AnswerField | HintToken RuleId HintLevel | ModelToken RuleId | RemainingToken
    deriving stock (Eq, Show)

-- Hints and models address slots. The whole sentence is only submitted.
actionTokens :: [ActionToken]
actionTokens = map SubmitToken answerFields
    <> [HintToken rule level | rule <- slotRules, level <- [minBound .. maxBound]]
    <> map ModelToken slotRules
    <> [RemainingToken]
  where slotRules = map slotRule [minBound .. maxBound]

actionTokenText :: ActionToken -> Text
actionTokenText token = case token of
    SubmitToken field -> "submit." <> answerFieldName field
    HintToken rule level -> "hint." <> ruleText rule <> "." <> hintLevelToken level
    ModelToken rule -> "model." <> ruleText rule
    RemainingToken -> "model.remaining"

-- The form spells hint levels independently of the JSON event log.
hintLevelToken :: HintLevel -> Text
hintLevelToken HintOne = "1"
hintLevelToken HintTwo = "2"

parseActionToken :: Text -> Maybe ActionToken
parseActionToken = parseCodeFrom actionTokens actionTokenText
