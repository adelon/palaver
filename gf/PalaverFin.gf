concrete PalaverFin of Palaver = open
  SyntaxFin,
  ParadigmsFin,
  PalaverStoryFin,
  Prelude
in {
flags coding=utf8 ;

  oper rglAndConj : SyntaxFin.Conj = and_Conj ;

  lincat
    N = SyntaxFin.N ;
    A = SyntaxFin.A ;
    S = SyntaxFin.S ;
    NP = SyntaxFin.NP ;
    VP = SyntaxFin.VP ;
    V = SyntaxFin.V ;
    Adv = SyntaxFin.Adv ;
    Conj = SyntaxFin.Conj ;
    SpatialRelation = SyntaxFin.Prep ;
    Utt = SyntaxFin.Utt ;
    BasicPhrase = {s : Str} ;

lin
  IndefN_Utt n = mkUtt (mkNP n) ;
  DefN_Utt n = mkUtt (mkNP n) ;
  PredA_Utt n a = mkUtt (mkS (mkCl (mkNP n) a)) ;
  Sentence_Utt sentence = lin Utt {s = CAPIT ++ (mkUtt sentence).s ++ SOFT_BIND ++ "."} ;
  IndefNP n = mkNP n ;
  DefNP n = mkNP n ;
  CoordNP conjunction left right = mkNP conjunction left right ;
  UseV_VP verb = mkVP verb ;
  AdvVP verbPhrase adverb = mkVP verbPhrase adverb ;
  PastPosS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  InitialAdvS adverb sentence = mkS adverb sentence ;
  NegPastExistentialS adverb _ noun = negPastLocExistN adverb noun ;
  Destination_Rel = to_Prep ;
  StaticLocation_Rel = in_Prep ;
  Source_Rel = from_Prep ;
  SpatialNP_Adv relation nounPhrase = SyntaxFin.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "Hei"} ;
  Leaving_Phrase = {s = "Näkemiin"} ;
  Gratitude_Phrase = {s = "Kiitos"} ;
  ThanksResponse_Phrase = {s = "Ole hyvä"} ;
  PoliteAttention_Phrase = {s = "Anteeksi"} ;
  Apology_Phrase = {s = "Anteeksi"} ;
  Agreement_Phrase = {s = "Kyllä"} ;
  Disagreement_Phrase = {s = "Ei"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  linref
    N = \noun -> (mkUtt (mkNP noun)).s ;
    V = \verb -> (mkUtt (mkVP verb)).s ;
    Adv = \adverb -> (mkUtt adverb).s ;
    Conj = \conjunction -> conjunction.s1 ++ conjunction.s2 ;
}
