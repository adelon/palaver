module Palaver.Content.Communication.Everyday.Copy
    ( PromptCopy (..), promptFor, czechPreferenceHelp, nameSentenceFeedback,
      placeSentenceFeedback, languageSentenceFeedback, personalSentenceFeedback ) where

import Data.Text (Text)
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Surface (promptSeparator, sentenceSeparator)
import Palaver.Copy (EverydayMessage (..), everydayText)
import Palaver.Language (Language)

data PromptCopy = PromptCopy { promptInstruction :: Text, conflictFeedback :: Text }
    deriving stock (Eq, Show)

promptFor :: Language -> EverydayCase -> PromptCopy
promptFor cue selected = case selected of
    RequestRoom{} -> prompt RoomRequest RoomConflict
    RequestHelp -> prompt HelpRequest HelpConflict
    AskMeetingDay -> meeting MeetingDayPrompt
    GiveMeetingDay{} -> meeting MeetingReply
    AskMeetingTime -> meeting MeetingTimePrompt
    GiveMeetingTime time ->
        let daypart = case time of
                MorningNine -> MeetingMorning
                AfternoonThree -> MeetingAfternoon
        in withFeedback (label MeetingSetting <> " (" <> label daypart <> ")" <> separator <> label MeetingReply) MeetingConflict
    AskMeetingPlace -> meeting MeetingPlacePrompt
    GiveMeetingPlace{} -> meeting MeetingReply
    AskClock -> prompt ClockQuestion ClockConflict
    TellClock time ->
        let daypart = case time of
                MorningNine -> ClockMorning
                AfternoonThree -> ClockAfternoon
        in withFeedback (setting daypart ClockReply) ClockConflict
    IdentifyItem pointing item ->
        let position = case pointing of
                CloseBy -> PointingNear
                OverThere -> PointingFar
        in withFeedback (setting position IdentifyObject <> ticketNote item IdentifyTicket) IdentifyConflict
    AskPrice _ item -> withFeedback (label PriceQuestion <> ticketNote item PriceTickets) PriceConflict
    GivePrice _ item _ -> withFeedback (setting PriceSeller PriceReply <> ticketNote item PriceTickets) PriceConflict
    RequestQuantity _ Apple -> prompt QuantityShop QuantityConflict
    RequestQuantity _ TravelTicket -> prompt QuantityTickets QuantityConflict
    GiveDestination{} -> prompt DestinationPrompt DestinationConflict
    AskTransport -> withFeedback (setting TransportSetting TransportQuestion) TransportConflict
    TravelBy{} -> withFeedback (setting TransportSetting TransportReply) TransportConflict
    AskLocation{} -> prompt LocationQuestion LocationConflict
    GiveLocation _ Here -> prompt LocationHere LocationConflict
    GiveLocation _ Near{} -> prompt LocationSentence LocationConflict
    RequestDrink{} -> prompt CafeOrder CafeOrderConflict
    AskAvailability{} -> prompt AvailabilityQuestion AvailabilityQuestionConflict
    ReplyAvailability{} -> prompt AvailabilityReply AvailabilityReplyConflict
    ExpressPreference{} -> prompt PreferencePrompt PreferenceConflict
    RequestBill -> prompt BillPrompt BillConflict
    AskName -> prompt NameQuestion NameQuestionConflict
    GiveName{} -> prompt NameReply NameReplyConflict
    AskToRepeat -> prompt RepeatPrompt RepairConflict
    AskToSlowDown -> prompt SlowerPrompt RepairConflict
    AskRole -> prompt RoleQuestion RoleQuestionFeedback
    GiveRole{} -> withFeedback (setting RoleSetting RoleReply) RoleConflict
    AskInterests -> prompt InterestQuestion InterestQuestionFeedback
    EnjoyActivity{} -> prompt ReplyInSentence InterestConflict
    AskLanguages -> prompt LanguageQuestion LanguageQuestionConflict
    SpeakLanguage{} -> prompt ReplyInSentence LanguageReplyConflict
    AskOrigin -> prompt OriginQuestion OriginQuestionConflict
    GiveOrigin{} -> prompt OriginReply OriginReplyConflict
    AskResidence -> prompt ResidenceQuestion ResidenceQuestionConflict
    GiveResidence{} -> prompt ReplyInSentence ResidenceReplyConflict
  where
    label = everydayText cue
    separator = promptSeparator cue
    withFeedback instruction conflict = PromptCopy instruction (label conflict)
    prompt instruction = withFeedback (label instruction)
    setting context action = label context <> separator <> label action
    meeting action = withFeedback (setting MeetingSetting action) MeetingConflict
    ticketNote Apple _ = ""
    ticketNote TravelTicket note = sentenceSeparator cue <> label note

czechPreferenceHelp, nameSentenceFeedback, placeSentenceFeedback, languageSentenceFeedback, personalSentenceFeedback :: Language -> Text
czechPreferenceHelp cue = everydayText cue CzechPreferenceHelp
nameSentenceFeedback cue = everydayText cue NameSentenceFeedback
placeSentenceFeedback cue = everydayText cue PlaceSentenceFeedback
languageSentenceFeedback cue = everydayText cue LanguageSentenceFeedback
personalSentenceFeedback cue = everydayText cue PersonalSentenceFeedback
