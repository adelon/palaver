concrete PalaverSwe of Palaver = open
  SyntaxSwe,
  (PX = ParamX),
  (CS = CommonScand),
  ParadigmsSwe,
  PalaverStorySwe,
  Prelude
in {
flags coding=utf8 ;

  oper rglAndConj : SyntaxSwe.Conj = and_Conj ;

  lincat
    N = SyntaxSwe.N ;
    A = SyntaxSwe.A ;
    S = SyntaxSwe.S ;
    NP = SyntaxSwe.NP ;
    VP = SyntaxSwe.VP ;
    V = SyntaxSwe.V ;
    Adv = SyntaxSwe.Adv ;
    Conj = SyntaxSwe.Conj ;
    SpatialRelation = SyntaxSwe.Prep ;
    Utt = SyntaxSwe.Utt ;
    BasicPhrase = {s : Str} ;

lin
  IndefN_Utt n = mkUtt (mkNP a_Det n) ;
  DefN_Utt n = mkUtt (mkNP the_Det n) ;
  PredA_Utt n a = mkUtt (mkS (mkCl (mkNP the_Det n) a)) ;
  Sentence_Utt sentence = lin Utt {s = CAPIT ++ (mkUtt sentence).s ++ SOFT_BIND ++ "."} ;
  IndefNP n = mkNP a_Det n ;
  DefNP n = mkNP the_Det n ;
  CoordNP conjunction left right = mkNP conjunction left right ;
  UseV_VP verb = mkVP verb ;
  AdvVP verbPhrase adverb = mkVP verbPhrase adverb ;
  PastPosS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  InitialAdvS adverb sentence = mkS adverb sentence ;
  NegPastExistentialS adverb _ noun = negPastLocExistN adverb noun ;
  Destination_Rel = to_Prep ;
  StaticLocation_Rel = in_Prep ;
  Source_Rel = from_Prep ;
  SpatialNP_Adv relation nounPhrase = SyntaxSwe.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "Hej"} ;
  Leaving_Phrase = {s = "Hej då"} ;
  Gratitude_Phrase = {s = "Tack"} ;
  ThanksResponse_Phrase = {s = "Varsågod"} ;
  PoliteAttention_Phrase = {s = "Ursäkta"} ;
  Apology_Phrase = {s = "Förlåt"} ;
  Agreement_Phrase = {s = "Ja"} ;
  Disagreement_Phrase = {s = "Nej"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  linref
    N = \noun -> noun.s ! PX.Sg ! CS.Indef ! CS.Nom ;
    V = \verb -> verb.s ! CS.VI (CS.VInfin CS.Act) ;
    Adv = \adverb -> adverb.s ;
    Conj = \conjunction -> conjunction.s1 ++ conjunction.s2 ;
}
