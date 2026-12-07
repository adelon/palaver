concrete PalaverSyntaxEng of PalaverSyntax = open SyntaxEng, (P = ParadigmsEng), (R = ResEng), (X = ParamX), Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxEng.N ; A = SyntaxEng.A ; V = SyntaxEng.V ;
  V2 = {rgl : SyntaxEng.V2 ; citation : Str} ;
  Adv = SyntaxEng.Adv ; NP = SyntaxEng.NP ; VP = SyntaxEng.VP ;
  Utt = SyntaxEng.Utt ; BasicPhrase = {s : Str} ;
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
-- Each projection is single-valued; reference variants belong in lexical data.
linref
  N = \noun -> noun.s ! X.Sg ! R.Nom ;
  A = \adjective -> adjective.s ! R.AAdj X.Posit R.Nom ;
  V = \verb -> verb.s ! R.VInf ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
