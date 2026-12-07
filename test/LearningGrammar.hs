module LearningGrammar (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Palaver.Content.Load (LoadedContent (..))
import Control.Monad (forM_, void)
import TestSupport (left, right)
import Palaver.GF.Presentation (Presentation (..))
import Palaver.Language (Language (..))
import Palaver.GF.Grammar
import Palaver.GF.Resources (GrammarId (..), Registry, registryGrammar)

tests :: IO LoadedContent -> TestTree
tests published = testGroup "learning grammar"
    [ testCase "typed expressions, morphology and surface codecs" (published >>= checkGrammar . loadedRegistry)
    ]

checkGrammar :: Registry -> IO ()
checkGrammar registry = do
    grammar <- right (registryGrammar registry LearningGrammar)
    py <- right (profile grammar "PalaverLexiconCmnPinyin" MandarinPinyin)
    sv <- right (profile grammar "PalaverLexiconSwe" (Natural Swedish))
    de <- right (profile grammar "PalaverLexiconGer" (Natural German))
    zh <- right (profile grammar "PalaverLexiconCmnHans" (Natural Mandarin))
    fr <- right (profile grammar "PalaverLexiconFre" (Natural French))
    fi <- right (profile grammar "PalaverLexiconFin" (Natural Finnish))
    cs <- right (profile grammar "PalaverLexiconCze" (Natural Czech))
    gloss <- right (profile grammar "PalaverLexiconSweGlossEng" SwedishEnglishGloss)
    adjective <- right (checkExpression grammar "red_A")
    noun <- right (checkExpression grammar "dog_N")
    expectedTree <- right (checkExpression grammar "PredA_Utt dog_N red_A")
    composed <- right (predicateAdjective grammar noun adjective)
    assertEqual "Structural application checks constituent types" expectedTree composed
    void (left (definiteNoun grammar adjective))
    repeated <- right (checkExpression grammar "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 (DefNP dog_N))")
    ambiguous <- expressionSpan grammar de repeated noun
    absent <- expressionSpan grammar de repeated adjective
    void (left ambiguous) -- Focus must occur exactly once on the displayed surface
    void (left absent)
    dogNP <- right (checkExpression grammar "DefNP dog_N")
    fill <- right (expressionTemplate grammar "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 ?)")
    compound <- right (fill "DefNP cat_N")
    void (left (fill "red_A"))
    forM_ ["DefNP dog_N", "CoordNP and_Conj ? ?"] $ \invalid ->
        left (void (expressionTemplate grammar invalid))
    expectedCompound <- right (checkExpression grammar "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 (DefNP cat_N))")
    assertEqual "Checked substitution preserves compound subtrees" expectedCompound compound
    void (left (predicateAdjective grammar dogNP adjective))
    other <- right (registryGrammar registry ResponseGrammar)
    foreignTree <- right (checkExpression other "book_N")
    void (left (definiteNoun grammar foreignTree)) -- Checked trees cannot cross grammars
    forms <- right =<< referenceForms grammar sv adjective
    assertEqual "Swedish adjective reference" ["röd"] forms
    let witness presentation expression expected = do
            checked <- right (checkExpression grammar expression)
            actual <- right =<< linearizeChecked grammar presentation checked
            assertEqual (show expression) expected actual
    witness de "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 (DefNP cat_N))" "der Hund hilft der Katze"
    witness zh "PredVP_Utt (DefNP dog_N) (ComplV2_VP see_V2 (DefNP book_N))" "狗看见书"
    witness zh "PredVP_Utt (DefNP cat_N) (ComplV2_VP see_V2 (DefNP apple_N))" "猫看见苹果"
    witness fr "PredA_Utt house_N red_A" "la maison est rouge"
    witness fr "PredA_Utt car_N cold_A" "la voiture est froide"
    witness fi "PredA_Utt house_N red_A" "talo on punainen"
    witness cs "PredA_Utt house_N red_A" "dům je červený"
    witness cs "PredA_Utt car_N cold_A" "auto je studené"
    witness fi "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 (DefNP cat_N))" "koira auttaa kissaa"
    witness cs "PredVP_Utt (DefNP dog_N) (ComplV2_VP help_V2 (DefNP cat_N))" "pes pomáhá kočce"
    witness fr "Greeting_Phrase" "Bonjour"
    witness fi "Greeting_Phrase" "Hei"
    witness cs "Greeting_Phrase" "Dobrý den"
    witness gloss "PredA_Utt dog_N cold_A" "dog-DEF be.PRS cold"
    witness sv "PredA_Utt dog_N cold_A" "hunden är kall"
    greeting <- right (checkExpression grammar "BasicPhrase_Utt Greeting_Phrase")
    han <- right =<< linearizeChecked grammar zh greeting
    pinyin <- right =<< linearizeChecked grammar py greeting
    assertEqual "One checked greeting supplies Han and pinyin: Han" "你好" han
    assertEqual "One checked greeting supplies Han and pinyin: pinyin" "nǐ hǎo" pinyin
    forM_ ["fox_N","PredA_Utt book_N cold_A"] $ \source -> do
        tree <- right (checkExpression grammar source)
        result <- referenceForms grammar py tree
        void (left result)
    assertEqual "Codec is a profile property: spaced text" "nǐ hǎo" (encodeSurface SpacedText "nǐ hǎo")
    assertEqual "Codec is a profile property: Han characters" "你好" (encodeSurface HanCharacters "你 好")
