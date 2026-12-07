concrete PalaverEng of Palaver = open
  SyntaxEng,
  (PX = ParamX),
  ParadigmsEng,
  (RE = ResEng),
  Prelude
in {
flags coding=utf8 ;

  oper rglAndConj : SyntaxEng.Conj = and_Conj ;

  lincat
    N = SyntaxEng.N ;
    A = SyntaxEng.A ;
    S = SyntaxEng.S ;
    NP = SyntaxEng.NP ;
    VP = SyntaxEng.VP ;
    V = SyntaxEng.V ;
    Adv = SyntaxEng.Adv ;
    Conj = SyntaxEng.Conj ;
    SpatialRelation = SyntaxEng.Prep ;
    Utt = SyntaxEng.Utt ;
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
  InitialAdvS adverb sentence = lin S {s = adverb.s ++ SOFT_BIND ++ "," ++ sentence.s} ;
  NegPastExistentialS adverb _ noun = lin S {
    s = (mkS pastTense positivePol (mkCl (mkNP no_Quant noun))).s ++ adverb.s
    } ;
  Destination_Rel = to_Prep ;
  StaticLocation_Rel = in_Prep ;
  Source_Rel = from_Prep ;
  SpatialNP_Adv relation nounPhrase = SyntaxEng.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "Hello"} ;
  Leaving_Phrase = {s = "Goodbye"} ;
  Gratitude_Phrase = {s = "Thank you"} ;
  ThanksResponse_Phrase = {s = "You’re welcome"} ;
  PoliteAttention_Phrase = {s = "Excuse me"} ;
  Apology_Phrase = {s = "Sorry"} ;
  Agreement_Phrase = {s = "Yes"} ;
  Disagreement_Phrase = {s = "No"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  linref
    N = \noun -> noun.s ! PX.Sg ! RE.Nom ;
    V = \verb -> verb.s ! RE.VInf ;
    Adv = \adverb -> adverb.s ;
    Conj = \conjunction -> conjunction.s1 ++ conjunction.s2 ;
}
