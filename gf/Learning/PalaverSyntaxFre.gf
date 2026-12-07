concrete PalaverSyntaxFre of PalaverSyntax = open SyntaxFre, (C = CommonRomance), (X = ParamX), Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxFre.N ; A = SyntaxFre.A ; V = SyntaxFre.V ;
  V2 = {rgl : SyntaxFre.V2 ; citation : Str} ;
  Adv = SyntaxFre.Adv ; NP = SyntaxFre.NP ; VP = SyntaxFre.VP ;
  Utt = SyntaxFre.Utt ; BasicPhrase = {s : Str} ;
lin
  IndefN_Utt noun = mkUtt (mkNP a_Det noun) ;
  DefN_Utt noun = mkUtt (mkNP the_Det noun) ;
  PredA_Utt noun adjective = mkUtt (mkS (mkCl (mkNP the_Det noun) adjective)) ;
  IndefNP noun = mkNP a_Det noun ;
  DefNP noun = mkNP the_Det noun ;
  UseV_VP verb = mkVP verb ;
  ComplV2_VP verb object = mkVP verb.rgl object ;
  PredVP_Utt subject predicate = mkUtt (mkS (mkCl subject predicate)) ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;
linref
  N = \noun -> noun.s ! X.Sg ;
  A = \adjective -> (mkUtt (mkAP adjective)).s ;
  V = \verb -> verb.s ! C.VInfin False ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
