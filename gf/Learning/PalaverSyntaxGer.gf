concrete PalaverSyntaxGer of PalaverSyntax = open SyntaxGer, (P = ParadigmsGer), (R = ResGer), (X = ParamX), Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxGer.N ; A = SyntaxGer.A ; V = SyntaxGer.V ;
  V2 = {rgl : SyntaxGer.V2 ; citation : Str} ;
  Adv = SyntaxGer.Adv ; NP = SyntaxGer.NP ; VP = SyntaxGer.VP ;
  Utt = SyntaxGer.Utt ; BasicPhrase = {s : Str} ;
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
  A = \adjective -> adjective.s ! X.Posit ! R.APred ;
  V = \verb -> R.useInfVP False (R.predV verb) ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
