module Palaver.Web.Routes (Route (..), routePath) where

import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8, decodeUtf8)
import Network.HTTP.Types.URI (urlEncode)
import Palaver.Content.Id
import Palaver.Types (AttemptId (..))
import Palaver.Learning.Types (RunId (..))

data Route = HomeRoute
    | PreferencesRoute
    | CourseRoute CourseId
    | VocabularyRoute CourseId
    | VocabularyStartRoute CourseId
    | VocabularySpeechRoute CourseId
    | PracticeRoute CourseId
    | PracticeStartRoute CourseId
    | ReviewRoute CourseId
    | LessonStartRoute CourseId LessonId
    | CheckStartRoute CourseId UnitId
    | ReferenceRoute CourseId
    | LessonReferenceRoute CourseId LessonId
    | RunRoute RunId
    | RunLearnRoute RunId
    | RunContinueRoute RunId
    | RunSpeechRoute RunId
    | RunAbandonRoute RunId
    | AttemptRoute AttemptId
    | AttemptRevealRoute AttemptId
    | AttemptSubmitRoute AttemptId
    | AttemptSpeechRoute AttemptId
    | InteractionActionRoute AttemptId
    | InteractionFinishRoute AttemptId
    | InteractionTraceRoute AttemptId
    | StaticRoute Text
    deriving stock (Eq, Show)

routePath :: Route -> Text
routePath route = case route of
    HomeRoute -> "/"
    PreferencesRoute -> "/preferences"
    CourseRoute course -> "/courses/" <> segment (unCourseId course)
    VocabularyRoute course -> "/courses/" <> segment (unCourseId course) <> "/vocabulary"
    VocabularyStartRoute course -> "/courses/" <> segment (unCourseId course) <> "/vocabulary/start"
    VocabularySpeechRoute course -> "/courses/" <> segment (unCourseId course) <> "/vocabulary/speech"
    PracticeRoute course -> "/courses/" <> segment (unCourseId course) <> "/practice"
    PracticeStartRoute course -> "/courses/" <> segment (unCourseId course) <> "/practice/start"
    ReviewRoute course -> "/courses/" <> segment (unCourseId course) <> "/review"
    LessonStartRoute course lesson -> "/courses/" <> segment (unCourseId course) <> "/lessons/" <> segment (unLessonId lesson) <> "/start"
    CheckStartRoute course unit -> "/courses/" <> segment (unCourseId course) <> "/checks/" <> segment (unUnitId unit) <> "/start"
    ReferenceRoute course -> "/courses/" <> segment (unCourseId course) <> "/reference"
    LessonReferenceRoute course lesson -> "/courses/" <> segment (unCourseId course) <> "/reference/" <> segment (unLessonId lesson)
    RunRoute run -> "/runs/" <> segment (unRunId run)
    RunLearnRoute run -> "/runs/" <> segment (unRunId run) <> "/learn"
    RunContinueRoute run -> "/runs/" <> segment (unRunId run) <> "/continue"
    RunSpeechRoute run -> "/runs/" <> segment (unRunId run) <> "/speech"
    RunAbandonRoute run -> "/runs/" <> segment (unRunId run) <> "/abandon"
    AttemptRoute attempt -> "/attempts/" <> segment (unAttemptId attempt)
    AttemptRevealRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/reveal"
    AttemptSubmitRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/submit"
    AttemptSpeechRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/speech"
    InteractionActionRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/interaction/action"
    InteractionFinishRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/interaction/finish"
    InteractionTraceRoute attempt -> "/attempts/" <> segment (unAttemptId attempt) <> "/interaction/trace"
    StaticRoute file -> "/static/" <> segment file
  where segment = decodeUtf8 . urlEncode True . encodeUtf8
