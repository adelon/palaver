abstract Palaver = {
flags
  coding=utf8 ;
  startcat=Utt ;

cat
  N ;
  A ;
  S ;
  NP ;
  VP ;
  V ;
  Adv ;
  Conj ;
  SpatialRelation ;
  Utt ;
  BasicPhrase ;

fun
  IndefN_Utt : N -> Utt ;
  DefN_Utt : N -> Utt ;
  PredA_Utt : N -> A -> Utt ;
  Sentence_Utt : S -> Utt ;
  IndefNP : N -> NP ;
  DefNP : N -> NP ;
  CoordNP : Conj -> NP -> NP -> NP ;
  UseV_VP : V -> VP ;
  AdvVP : VP -> Adv -> VP ;
  PastPosS : NP -> VP -> S ;
  InitialAdvS : Adv -> S -> S ;
  NegPastExistentialS : Adv -> V -> N -> S ;
  Destination_Rel : SpatialRelation ;
  StaticLocation_Rel : SpatialRelation ;
  Source_Rel : SpatialRelation ;
  SpatialNP_Adv : SpatialRelation -> NP -> Adv ;
  Greeting_Phrase : BasicPhrase ;
  Leaving_Phrase : BasicPhrase ;
  Gratitude_Phrase : BasicPhrase ;
  ThanksResponse_Phrase : BasicPhrase ;
  PoliteAttention_Phrase : BasicPhrase ;
  Apology_Phrase : BasicPhrase ;
  Agreement_Phrase : BasicPhrase ;
  Disagreement_Phrase : BasicPhrase ;
  BasicPhrase_Utt : BasicPhrase -> Utt ;
}
