concrete PalaverLexiconCmnPinyin of PalaverLexicon = open Prelude in {
flags coding=utf8 ;
lincat N, V, V2, Adv, NP, VP, Utt, BasicPhrase = {s : Str} ;
       A = {s, neg : Str} ;
lin
  book_N = ss "shū" ;
  apple_N = ss "píngguǒ" ;
  student_N = ss "xuéshēng" ;
  tired_A = {s = "lèi" ; neg = "bú"} ;
  cold_A = {s = "lěng" ; neg = "bù"} ;
  Greeting_Phrase = ss "nǐ hǎo" ;
  Leaving_Phrase = ss "zàijiàn" ;
  Gratitude_Phrase = ss "xièxie" ;
  ThanksResponse_Phrase = ss "bú kèqi" ;
  PoliteAttention_Phrase = ss "qǐngwèn" ;
  Apology_Phrase = ss "duìbuqǐ" ;
  BasicPhrase_Utt phrase = phrase ;

  -- Pinyin covers only the authored words and basic phrases.
  fox_N, dog_N, cat_N, car_N, house_N, red_A = variants {} ;
  come_V, work_V, go_V, fetch_V2, see_V2, help_V2, there_Adv = variants {} ;
  IndefN_Utt, DefN_Utt, IndefNP, DefNP, UseV_VP = \_ -> variants {} ;
  PredA_Utt, ComplV2_VP, PredVP_Utt = \_,_ -> variants {} ;
linref N, A, BasicPhrase = \word -> word.s ;
}
