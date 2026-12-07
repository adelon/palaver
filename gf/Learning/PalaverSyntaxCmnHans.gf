concrete PalaverSyntaxCmnHans of PalaverSyntax = open SyntaxChi, (P = ParadigmsChi), (R = ResChi), (X = ParamX), Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxChi.N ; A = SyntaxChi.A ; V = SyntaxChi.V ;
  V2 = {rgl : SyntaxChi.V2 ; citation : Str} ;
  Adv = SyntaxChi.Adv ; NP = SyntaxChi.NP ; VP = SyntaxChi.VP ;
  Utt = SyntaxChi.Utt ; BasicPhrase = {s : Str} ;
lin
  IndefN_Utt noun = mkUtt (mkNP a_Det noun) ;
  DefN_Utt noun = mkUtt (mkNP noun) ;
  PredA_Utt noun adjective = mkUtt (mkS (mkCl (mkNP noun) adjective)) ;
  IndefNP noun = mkNP a_Det noun ;
  DefNP noun = mkNP noun ;
  UseV_VP verb = mkVP verb ;
  ComplV2_VP verb object = mkVP verb.rgl object ;
  PredVP_Utt subject predicate = mkUtt (mkS (mkCl subject predicate)) ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;
-- Each projection is single-valued; reference variants belong in lexical data.
linref
  N = \noun -> noun.s ;
  A = \adjective -> adjective.s ! R.Attr ;
  V = \verb -> verb.s ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
