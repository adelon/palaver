concrete PalaverGer of Palaver = open
  SyntaxGer,
  (PX = ParamX),
  ParadigmsGer,
  (RG = ResGer),
  Prelude
in {
flags coding=utf8 ;

  oper rglAndConj : SyntaxGer.Conj = and_Conj ;

  lincat
    N = SyntaxGer.N ;
    A = SyntaxGer.A ;
    S = SyntaxGer.S ;
    NP = SyntaxGer.NP ;
    VP = SyntaxGer.VP ;
    V = SyntaxGer.V ;
    Adv = SyntaxGer.Adv ;
    Conj = SyntaxGer.Conj ;
    SpatialRelation = SyntaxGer.Prep ;
    Utt = SyntaxGer.Utt ;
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
  NegPastExistentialS adverb _ noun = mkS adverb (mkS pastTense positivePol (mkCl (mkNP no_Quant noun))) ;
  Destination_Rel = inAcc_Prep ;
  StaticLocation_Rel = inDat_Prep ;
  Source_Rel = mkPrep "aus" dative ;
  SpatialNP_Adv relation nounPhrase = SyntaxGer.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "Hallo"} ;
  Leaving_Phrase = {s = "Auf Wiedersehen"} ;
  Gratitude_Phrase = {s = "Danke"} ;
  ThanksResponse_Phrase = {s = "Gerne"} ;
  PoliteAttention_Phrase = {s = "Entschuldigung"} ;
  Apology_Phrase = {s = "Entschuldigung"} ;
  Agreement_Phrase = {s = "Ja"} ;
  Disagreement_Phrase = {s = "Nein"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  linref
    N = \noun -> noun.s ! PX.Sg ! RG.Nom ;
    V = \verb -> verb.s ! RG.VInf False ;
    Adv = \adverb -> adverb.s ;
    Conj = \conjunction -> conjunction.s1 ++ conjunction.s2 ;
}
