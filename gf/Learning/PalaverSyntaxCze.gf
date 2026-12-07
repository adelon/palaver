concrete PalaverSyntaxCze of PalaverSyntax = open SyntaxCze, Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxCze.N ; A = SyntaxCze.A ; V = SyntaxCze.V ;
  V2 = {rgl : SyntaxCze.V2 ; citation : Str} ;
  Adv = SyntaxCze.Adv ; NP = SyntaxCze.NP ; VP = SyntaxCze.VP ;
  Utt = SyntaxCze.Utt ; BasicPhrase = {s : Str} ;
lin
  IndefN_Utt noun = mkUtt (mkNP noun) ;
  DefN_Utt noun = mkUtt (mkNP noun) ;
  PredA_Utt noun adjective = mkUtt (mkS (mkCl (mkNP noun) adjective)) ;
  IndefNP noun = mkNP noun ;
  DefNP noun = mkNP noun ;
  UseV_VP verb = mkVP verb ;
  ComplV2_VP verb object = mkVP verb.rgl object ;
  PredVP_Utt subject predicate = mkUtt (mkS (mkCl subject predicate)) ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;
linref
  N = \noun -> noun.snom ;
  A = \adjective -> adjective.msnom ;
  V = \verb -> verb.inf ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
