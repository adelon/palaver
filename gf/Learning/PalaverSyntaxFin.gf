concrete PalaverSyntaxFin of PalaverSyntax = open SyntaxFin, Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxFin.N ; A = SyntaxFin.A ; V = SyntaxFin.V ;
  V2 = {rgl : SyntaxFin.V2 ; citation : Str} ;
  Adv = SyntaxFin.Adv ; NP = SyntaxFin.NP ; VP = SyntaxFin.VP ;
  Utt = SyntaxFin.Utt ; BasicPhrase = {s : Str} ;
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
  N = \noun -> (mkUtt (mkNP noun)).s ;
  A = \adjective -> (mkUtt (mkAP adjective)).s ;
  V = \verb -> (mkUtt (mkVP verb)).s ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
