module Palaver.Copy.Message
    ( Message (..), UiMessage (..), DescriptionMessage (..), EverydayMessage (..), StrokeCount (..), renderCount, number ) where

import Data.Data (Data)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Language (Language)

data Message = UI UiMessage | Description DescriptionMessage | LanguageName Language | Everyday EverydayMessage

data StrokeCount = Strokes Int | CountPlaceholder deriving stock (Data, Eq, Show)

number :: Int -> Text
number = T.pack . show

renderCount :: StrokeCount -> Text -> Text
renderCount CountPlaceholder template = template
renderCount (Strokes count) template = T.replace "{count}" (number count) template

data UiMessage = UiHome | UiYourCourses | UiStartNewCourse | UiExit | UiSkipToContent | UiListen
    | UiSpeechPreparing | UiSpeechReady | UiSpeechUnavailable
    | UiMatchTitle | UiMatchInstruction | UiMatchCorrect | UiMatchIncorrect
    | UiMatchComplete | UiMatched | UiContinue | UiMatchKeyboard
    | UiClozeTitle | UiClozeChoices | UiClozeRetry | UiIncorrect
    | UiTranslate | UiCheckAnswer | UiShowAnswer | UiShowSolution | UiYourAnswer | UiPreviousAnswers
    | UiCorrect | UiCorrectSentence | UiPractised | UiStandardSpelling | UiTryAgain | UiTryAgainSentence | UiDifferentMeaning
    | UiFinishExpression | UiEmptyAnswer | UiAnswerLimit Int | UiCheckLimited | UiCheckUnavailable
    | UiTryWord | UiAddWord | UiRemoveWord | UiTypingHelp | UiSwedishMarks
    | UiLanguageSelectorLabel | UiChangeLanguage | UiApply | UiPrimaryNavigation | UiCourseProgress | UiProgressComplete Int Int
    | UiCompleted | UiHint | UiAnotherHint | UiReview | UiContinueLesson | UiBackToCourse
    | UiRecallRating | UiAgain | UiHard | UiGood | UiEasy | UiWriting | UiWriteCharacter Int Int
    | UiScriptTrace | UiScriptRecall | UiScriptLoading | UiScriptLoadError | UiScriptSaveError
    | UiScriptReconcile | UiScriptRecallRating | UiScriptCompleted | UiScriptRevealed | UiScriptRequiresJs
    | UiScriptSaving | UiActionUnavailable | UiScriptMistakes StrokeCount
    | UiStartLesson | UiReplayLesson | UiEndSession | UiVocabulary | UiPractice
    | UiFirstComplete | UiOtherLanguageLessons | UiSessionComplete | UiSessionEnded
    | UiRecallMeaning | UiChooseArticle | UiDescribeObject | UiWritingArea | UiNoReviews | UiContinueLearning
    | UiReadyCards Int | UiReviewWords | UiStepProgress Int Int
    | UiStoryProgress Int Int | UiStoryQuestion | UiStoryTranslation | UiStoryTranscript | UiStoryFinished | UiStoryBlank
    | UiHelp | UiAnswer | UiAboutAnswer | UiRateSavedResponse | UiAssistedAgain | UiSkipReview
    | UiEnglishGloss | UiGlossKey
    | UiStepByStep | UiSubject | UiAdjective | UiWholeSentence | UiSubmissionLimit Int | UiHistoryFull | UiShorterAnswer | UiRemainingHints
    | UiRephraseOrSolution | UiCompleteOrSolution | UiRetryOrSolution
    | UiInteractionHistory
    | UiOutsideCoverage | UiArticleRetry | UiBodyTooLarge | UiReloadPage | UiStalePage | UiReopenSession | UiPageNotFound
    | UiLearn | UiNextLesson | UiCourseOutline | UiExtraLessons | UiUpcoming | UiInProgress
    | UiCourseComplete | UiCourseCompleteHelp | UiSessionOptions | UiSavedSessions
    | UiContinueWithAnswer | UiPractisedWithHelp | UiExplanation | UiReviewSkipped
    | UiLearnWords | UiNextWords | UiContinueVocabulary | UiBackToVocabulary | UiYourVocabulary
    | UiDueReviews Int | UiVocabularyCaughtUp
    | UiReference | UiMixedPractice | UiStartPractice | UiContinuePractice | UiPracticeHelp | UiPracticeEmpty | UiBackToPractice | UiReviewOnly | UiContinueReview
    | UiUnitCheck | UiStartUnitCheck | UiContinueUnitCheck | UiUnitCheckHelp Int | UiUnitPassed | UiCoveredByCheck
    | UiCheckNeedsPractice | UiCheckPositionUnchanged | UiLeaveCheckAndLearn | UiUnitCheckUnknown
    deriving stock (Data, Eq,Show)

data DescriptionMessage
    = FormFits | CompareSubjects | ReviseForm | SentenceRecognized
    | DifferentInterpretation | IncompleteSentence | UnrecognizedSentence
    | SentenceCheckLimited | SentenceCheckUnavailable
    | DefiniteArticleHelp | DefiniteNounHelp | PredicateBaseHelp | PredicateAgreementHelp
    deriving stock (Data, Eq, Show)

data EverydayMessage
    = RoomRequest | HelpRequest | RoomConflict | HelpConflict
    | MeetingSetting | MeetingDayPrompt | MeetingTimePrompt | MeetingPlacePrompt | MeetingReply | MeetingMorning | MeetingAfternoon | MeetingConflict
    | ClockQuestion | ClockMorning | ClockAfternoon | ClockReply | ClockConflict
    | PointingNear | PointingFar | IdentifyObject | IdentifyTicket | IdentifyConflict
    | PriceQuestion | PriceSeller | PriceReply | PriceTickets | PriceConflict
    | QuantityShop | QuantityTickets | QuantityConflict
    | DestinationPrompt | DestinationConflict
    | TransportSetting | TransportQuestion | TransportReply | TransportConflict
    | LocationQuestion | LocationSentence | LocationHere | LocationConflict
    | CafeOrder | CafeOrderConflict
    | AvailabilityQuestion | AvailabilityReply | AvailabilityQuestionConflict | AvailabilityReplyConflict
    | PreferencePrompt | PreferenceConflict
    | BillPrompt | BillConflict
    | CzechPreferenceHelp
    | NameQuestion | NameReply | NameQuestionConflict | NameReplyConflict
    | NameSentenceFeedback
    | RepeatPrompt | SlowerPrompt | RepairConflict
    | OriginQuestion | OriginReply | OriginQuestionConflict | OriginReplyConflict
    | ResidenceQuestion | ReplyInSentence | ResidenceQuestionConflict | ResidenceReplyConflict
    | PlaceSentenceFeedback
    | LanguageQuestion | LanguageQuestionConflict | LanguageReplyConflict
    | LanguageSentenceFeedback
    | RoleSetting | RoleQuestion | RoleReply | RoleConflict
    | InterestQuestion | InterestConflict
    | PersonalSentenceFeedback
    | RoleQuestionFeedback
    | InterestQuestionFeedback
