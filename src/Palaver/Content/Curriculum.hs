module Palaver.Content.Curriculum (courses) where

import Palaver.Content.Course (CourseSource)
import Palaver.Content.Curriculum.Swedish qualified as Swedish
import Palaver.Content.Curriculum.German qualified as German
import Palaver.Content.Curriculum.Mandarin qualified as Mandarin
import Palaver.Content.Curriculum.French qualified as French
import Palaver.Content.Curriculum.Phrasebook qualified as Phrasebook
import Palaver.Content.Curriculum.Everyday (withEveryday)

courses :: [CourseSource]
courses = map withEveryday
    [Swedish.course,German.course,Mandarin.course,French.course,Phrasebook.english,Phrasebook.finnish,Phrasebook.czech]
