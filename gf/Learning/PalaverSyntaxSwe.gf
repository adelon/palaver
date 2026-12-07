concrete PalaverSyntaxSwe of PalaverSyntax = open SyntaxSwe, (P = ParadigmsSwe), (R = CommonScand), (X = ParamX), Prelude in {
flags coding=utf8 ;
lincat
  N = SyntaxSwe.N ; A = SyntaxSwe.A ; V = SyntaxSwe.V ;
  V2 = {rgl : SyntaxSwe.V2 ; citation : Str} ;
  Adv = SyntaxSwe.Adv ; NP = SyntaxSwe.NP ; VP = SyntaxSwe.VP ;
  Utt = SyntaxSwe.Utt ; BasicPhrase = {s : Str} ;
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
  N = \noun -> noun.s ! X.Sg ! R.Indef ! R.Nom ;
  A = \adjective -> adjective.s ! R.AF (R.APosit (R.Strong (R.GSg R.Utr))) R.Nom ;
  V = \verb -> verb.s ! R.VI (R.VInfin R.Act) ;
  V2 = \verb -> verb.citation ;
  Adv = \adverb -> adverb.s ;
  BasicPhrase = \phrase -> phrase.s ;
}
