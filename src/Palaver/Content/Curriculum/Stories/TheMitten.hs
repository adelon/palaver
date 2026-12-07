module Palaver.Content.Curriculum.Stories.TheMitten (story) where

import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Content.Localized (localized)
import Palaver.Language (Language (..))
import Palaver.Content.Story

story :: StorySpec
story = StorySpec "the-mitten" English
    (localized ((German,"Der Fausthandschuh") :| [(French,"La moufle")]))
    (
      Passage "Sentence_Utt (InitialPastExistentialS once_Adv (IndefNP oldMan_N))"
        :| [ Question
                { questionPassage = "Sentence_Utt (InitialAdvS oneDay_Adv (PastPosS (UsePronNP he_Pron) (ComplV2_VP lose_V2 Total_Object (IndefNP ?))))"
                , questionAnswer = "mitten_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "pelt_N" :| ["mouse_N"]
                }
           , Question
                { questionPassage = "Sentence_Utt (PastPosS (IndefNP ?) (UseV_VP comeBy_V))"
                , questionAnswer = "tinyMouse_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "littleFrog_N" :| ["quickHare_N"]
                }
           , Passage "Concat_Utt (Sentence_Utt (PastPosS (DefNP mouse_N) (ClimbInto_VP (DefNP mitten_N)))) (Sentence_Utt (PastPosS (DefNP mouse_N) (UseV_VP sitDown_V)))"
           , Passage "Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP littleFrog_N) (UseV_VP hopBy_V)))) (WhoIn_Utt (ThisNP mitten_N))"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP tinyMouseName_N))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP littleFrogName_N))) CanIComeInToo_Utt"
           , Passage "YesComeIn_Utt"
           , Passage "Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP littleFrogName_N) (ClimbInto_VP (DefNP mitten_N))))"
           , Passage "Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP quickHare_N) (UseV_VP runBy_V)))) (WhoIn_Utt (ThisNP mitten_N))"
           , Passage "Concat_Utt (NP_Utt (ConjNPList and_Conj (BaseNPList (BareNP tinyMouseName_N) (BareNP littleFrogName_N)))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP quickHareName_N))) CanIComeInToo_Utt"
           , Passage "Concat_Utt YesComeIn_Utt (Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP quickHareName_N) (ClimbInto_VP (DefNP mitten_N)))))"
           , Question
                { questionPassage = "Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP ?) (UseV_VP comeBy_V)))) (WhoIn_Utt (ThisNP mitten_N))"
                , questionAnswer = "fox_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "quickHare_N" :| ["wolf_N"]
                }
           , Passage "Concat_Utt (NP_Utt (ConjNPList and_Conj (ConsNPList (BareNP tinyMouseName_N) (BaseNPList (BareNP littleFrogName_N) (BareNP quickHareName_N))))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP sisterFoxName_N))) CanIComeInToo_Utt"
           , Passage "Concat_Utt YesComeIn_Utt (Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP sisterFoxName_N) (ClimbInto_VP (DefNP mitten_N)))))"
           , Passage "Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP wolf_N) (UseV_VP runBy_V)))) (WhoIn_Utt (ThisNP mitten_N))"
           , Passage "Concat_Utt (NP_Utt (ConjNPList and_Conj (ConsNPList (BareNP tinyMouseName_N) (ConsNPList (BareNP littleFrogName_N) (BaseNPList (BareNP quickHareName_N) (BareNP sisterFoxName_N)))))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP brotherWolfName_N))) CanIComeInToo_Utt"
           , Passage "Concat_Utt YesComeIn_Utt (Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP brotherWolfName_N) (ClimbInto_VP (DefNP mitten_N)))))"
           , Passage "Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP bear_N) (UseV_VP walkBy_V)))) (WhoIn_Utt (ThisNP mitten_N))"
           , Passage "Concat_Utt (NP_Utt (ConjNPList and_Conj (ConsNPList (BareNP tinyMouseName_N) (ConsNPList (BareNP littleFrogName_N) (ConsNPList (BareNP quickHareName_N) (BaseNPList (BareNP sisterFoxName_N) (BareNP brotherWolfName_N))))))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP bigBearName_N))) CanIComeInToo_Utt"
           , Passage "Concat_Utt YesComeIn_Utt (Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP bigBearName_N) (ClimbInto_VP (DefNP mitten_N)))))"
           , Passage "Concat_Utt Grunt_Utt (Concat_Utt (Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP boar_N) (UseV_VP runBy_V)))) (WhoIn_Utt (ThisNP mitten_N)))"
           , Passage "Concat_Utt (NP_Utt (ConjNPList and_Conj (ConsNPList (BareNP tinyMouseName_N) (ConsNPList (BareNP littleFrogName_N) (ConsNPList (BareNP quickHareName_N) (ConsNPList (BareNP sisterFoxName_N) (BaseNPList (BareNP brotherWolfName_N) (BareNP bigBearName_N)))))))) WhoAreYou_Utt"
           , Passage "Concat_Utt (Sentence_Utt (PresentPredNP_S (UsePronNP i_Pron) (BareNP proudBoarName_N))) CanIComeInToo_Utt"
           , Passage "Concat_Utt (Concat_Utt YesComeIn_Utt (Sentence_Utt (InitialAdvS so_Adv (PastPosS (BareNP proudBoarName_N) (ClimbInto_VP (DefNP mitten_N)))))) (Sentence_Utt (InitialAdvS now_Adv (PastPosS (DefPluralNP animal_N) (AdvVP (UseV_VP sit_V) togetherInside_Adv))))"
           , Question
                { questionPassage = "Sentence_Utt (InitialAdvS then_Adv (PastPosS (IndefNP ?) (UseV_VP comeBy_V)))"
                , questionAnswer = "hunter_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "oldMan_N" :| ["bear_N"]
                }
           , Passage "Sentence_Utt (SeeMittenMoving_S (UsePronNP he_Pron))"
           , Passage "Sentence_Utt (PastPosS (UsePronNP he_Pron) (ComplV2_VP fireAt_V2 Total_Object (InanimatePronNP mitten_N)))"
           , Question
                { questionPassage = "Sentence_Utt (InitialPastExistentialAdvS suddenly_Adv (IndefPluralNP ?) everywhere_Adv)"
                , questionAnswer = "pelt_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "mitten_N" :| ["animal_N"]
                }
           ])
