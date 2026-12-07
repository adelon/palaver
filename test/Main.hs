module Main (main) where

import Test.Tasty
import Palaver.Content.Load (loadContent)
import Palaver.GF.Resources (loadGrammarPaths)
import AuthorTools qualified
import Communication qualified
import CommunicationStore qualified
import ConstructionCourses qualified
import ConstructionGrammar qualified
import ContentResources qualified
import Descriptions qualified
import CourseGolden qualified
import CopyTest qualified
import Exception qualified
import FSRS qualified
import FinnishPoliteness qualified
import LearningGrammar qualified
import Migrations qualified
import LearningStore qualified
import LearningUX qualified
import Production qualified
import Stories qualified
import StudySpeech qualified
import WebGolden qualified
import TestSupport (recordErrorLog)

main :: IO ()
main = recordErrorLog >>= \errors -> defaultMain $ testGroup "Palaver"
    [ Migrations.tests
    , AuthorTools.tests
    , CopyTest.tests
    , Exception.tests
    , FSRS.tests
    , LearningStore.tests
    , withResource loadPublished (const (pure ())) $ \published ->
        testGroup "courses"
            [ CourseGolden.tests published
            , WebGolden.tests published errors
            , LearningGrammar.tests published
            , ConstructionGrammar.tests published
            , Communication.tests published
            , CommunicationStore.tests published
            , Production.tests published
            , Stories.tests published
            , FinnishPoliteness.tests published
            , Descriptions.tests published
            , StudySpeech.tests published
            , LearningUX.tests published
            , ContentResources.tests published
            , ConstructionCourses.tests published
            ]
    ]
  where
    loadPublished = loadGrammarPaths >>= loadContent >>= either (fail . show) pure
