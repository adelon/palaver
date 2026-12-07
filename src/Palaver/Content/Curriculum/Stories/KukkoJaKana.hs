module Palaver.Content.Curriculum.Stories.KukkoJaKana (story) where

import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Content.Localized (localized)
import Palaver.Language (Language (..))
import Palaver.Content.Story

story :: StorySpec
story = StorySpec "kukko-ja-kana" Finnish
    (localized ((English,"The Rooster and the Hen") :| [(German,"Der Hahn und die Henne"), (Swedish,"Tuppen och hönan"), (Czech,"Kohout a slepice"), (Mandarin,"公鸡和母鸡"), (French,"Le coq et la poule")]))
    (
      Question
                { questionPassage = "Sentence_Utt (InitialAdvS once_Adv (PastPosS (CoordNP and_Conj (IndefNP rooster_N) (IndefNP hen_N)) (AdvVP (UseV_VP go_V) (SpatialNP_Adv ? (DefNP sauna_N)))))"
                , questionAnswer = "Destination_Rel"
                , questionContrast = GrammaticalMeaning
                , questionDistractors = "Source_Rel" :| []
                }
        :| [ Passage "Sentence_Utt (NegPastExistentialS there_Adv be_V water_N)"
           , Question
                { questionPassage = "Sentence_Utt (CoordS and_Conj (VerbInitialPastS (DefNP rooster_N) (ComplV2V_VP command_V2V (DefNP hen_N) fetch_V2 Partitive_Object (MassNP water_N))) (CoordS and_Conj (AnaphoricAdvPastS (DefNP rooster_N) self_Adv (ComplV2_VP hit_V2 Partitive_Object (MassNP ?))) (AnaphoricPastS (DefNP rooster_N) (AdvVP (UseV_VP rise_V) (SpatialNP_Adv ExternalDestination_Rel (IndefPluralNP bench_N))))))"
                , questionAnswer = "steam_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "water_N" :| ["iron_N"]
                }
           , Passage "Colon_Utt (CommaS (PastPosS (DefNP hen_N) (AdvVP (UseV_VP go_V) (SpatialNP_Adv ExternalDestination_Rel (DefNP well_N)))) (AnaphoricPastS (DefNP hen_N) (UseV_VP say_V)))"
           , Question
                { questionPassage = "AddressImp_Utt good_A well_N dear_A well_N (ComplV3_VP give_V3 Partitive_Object (MassNP ?) (UsePronNP i_Pron))"
                , questionAnswer = "water_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "steam_N" :| ["iron_N"]
                }
           , Passage "Exclamation_Utt (ConditionalS (PresentProDropS FirstSingular_Person (TransferToAddressee_VP give_V3)) if_Subj (PresentProDropS SecondSingular_Person (ComplV3_VP bring_V3 Total_Object (DefNP cup_N) (UsePronNP i_Pron))))"
           , Passage "Colon_Utt (CoordS and_Conj (PastPosS (DefNP hen_N) (AdvVP (UseV_VP go_V) (PrepNP_Adv toPerson_Prep (DefNP hostess_N)))) (KnowingPossessionPastS (DefNP hen_N) (UseV_VP say_V) (MentionedNP hostess_N) (DefNP cup_N)))"
           , Passage "AddressImp_Utt good_A hostess_N dear_A hostess_N (ComplV3_VP give_V3 Total_Object (DefNP cup_N) (UsePronNP i_Pron))"
           , Question
                { questionPassage = "Exclamation_Utt (ConditionalS (PresentProDropS FirstSingular_Person (TransferToAddressee_VP give_V3)) if_Subj (PresentProDropS SecondSingular_Person (ComplV2_VP bring_V2 Total_Object (DefPluralNP ?))))"
                , questionAnswer = "shoe_N"
                , questionContrast = LexicalMeaning
                , questionDistractors = "cup_N" :| ["awl_N"]
                }
           , Passage "Colon_Utt (CoordS and_Conj (PastPosS (DefNP hen_N) (AdvVP (UseV_VP go_V) (PrepNP_Adv toPerson_Prep (DefNP cobbler_N)))) (AnaphoricPastS (DefNP hen_N) (UseV_VP say_V)))"
           , Passage "AddressImp_Utt good_A cobbler_N beautiful_A cobbler_N (ComplV3_VP give_V3 Total_Object (IndefPluralNP shoe_N) (UsePronNP i_Pron))"
           , Passage "Sentence_Utt (ConditionalS (PresentProDropS FirstSingular_Person (TransferToAddressee_VP give_V3)) if_Subj (PresentProDropS SecondSingular_Person (ComplV3_VP bring_V3 Total_Object (DefNP awl_N) (UsePronNP i_Pron))))"
           , Passage "Colon_Utt (CoordS and_Conj (PastPosS (DefNP hen_N) (AdvVP (UseV_VP go_V) (PrepNP_Adv toPerson_Prep (DefNP smith_N)))) (AnaphoricPastS (DefNP hen_N) (UseV_VP say_V)))"
           , Passage "AddressImp_Utt good_A smith_N beautiful_A smith_N (ComplV3_VP give_V3 Total_Object (DefNP awl_N) (UsePronNP i_Pron))"
           , Question
                { questionPassage = "Sentence_Utt (ConditionalS (PresentProDropS FirstSingular_Person (TransferToAddressee_VP give_V3)) if_Subj (PresentProDropS ? (ComplV2_VP bring_V2 Partitive_Object (MassNP iron_N))))"
                , questionAnswer = "SecondSingular_Person"
                , questionContrast = GrammaticalMeaning
                , questionDistractors = "FirstSingular_Person" :| ["ThirdSingular_Person"]
                }
           , Passage "Colon_Utt (CoordS and_Conj (PastPosS (DefNP hen_N) (AdvVP (UseV_VP go_V) (PrepNP_Adv toPerson_Prep (DefNP bog_N)))) (AnaphoricPastS (DefNP hen_N) (UseV_VP say_V)))"
           , Passage "AddressImpPeriod_Utt good_A bog_N beautiful_A bog_N (ComplV3_VP give_V3 Partitive_Object (MassNP iron_N) (UsePronNP i_Pron))"
           , Passage "Sentence_Utt (CommaS (VerbInitialPastS (DefNP bog_N) (ComplV2_VP give_V2 Partitive_Object (MassNP iron_N))) (CommaS (SemicolonS (VerbInitialPastS (DefNP hen_N) (ComplTakeV3_VP take_V3 Total_Object (DefNP iron_N) (DefNP smith_N))) (VerbInitialPastS (DefNP smith_N) (ComplV2_VP give_V2 Total_Object (DefNP awl_N)))) (CommaS (SemicolonS (VerbInitialPastS (DefNP hen_N) (ComplTakeV3_VP take_V3 Total_Object (DefNP awl_N) (DefNP cobbler_N))) (VerbInitialPastS (DefNP cobbler_N) (ComplV2_VP give_V2 Total_Object (DefPluralNP shoe_N)))) (VerbInitialPastS (DefNP hen_N) (ComplTakeV3_VP take_V3 Total_Object (DefPluralNP shoe_N) (DefNP hostess_N))))))"
           , Passage "Sentence_Utt (SemicolonS (CoordS and_Conj (PastPosS (DefNP hostess_N) (ComplV2_VP give_V2 Total_Object (DefNP cup_N))) (PastPosS (DefNP hen_N) (ComplTakeV3_VP take_V3 Total_Object (DefNP cup_N) (DefNP well_N)))) (CoordS and_Conj (PastPosS (DefNP well_N) (ComplV2_VP give_V2 Partitive_Object (MassNP water_N))) (PastPosS (DefNP hen_N) (ComplTakeV3_VP take_V3 Total_Object (DefNP water_N) (DefNP rooster_N)))))"
           , Question
                { questionPassage = "But_Utt but_Conj (PastPerfectResultS (DefNP rooster_N) be_V meanwhile_Adv (SpatialNP_Adv ? (DefNP sauna_N)) die_V)"
                , questionAnswer = "StaticLocation_Rel"
                , questionContrast = GrammaticalMeaning
                , questionDistractors = "Source_Rel" :| []
                }
           ])
