abstract PalaverSyntax = {
flags coding=utf8 ; startcat=Utt ;
cat N ; A ; V ; V2 ; Adv ; NP ; VP ; Utt ; BasicPhrase ;
fun
  IndefN_Utt : N -> Utt ;
  DefN_Utt : N -> Utt ;
  PredA_Utt : N -> A -> Utt ;
  IndefNP : N -> NP ;
  DefNP : N -> NP ;
  UseV_VP : V -> VP ;
  ComplV2_VP : V2 -> NP -> VP ;
  PredVP_Utt : NP -> VP -> Utt ;
  BasicPhrase_Utt : BasicPhrase -> Utt ;
}
