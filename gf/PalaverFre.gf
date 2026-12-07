concrete PalaverFre of Palaver = open
  SyntaxFre,
  (C = CommonRomance),
  (E = ExtendFre),
  (G = GrammarFre),
  (X = ParamX),
  Prelude
in {
flags coding=utf8 ;

  oper rglAndConj : SyntaxFre.Conj = and_Conj ;

  lincat
    N = SyntaxFre.N ;
    A = SyntaxFre.A ;
    S = SyntaxFre.S ;
    NP = SyntaxFre.NP ;
    VP = SyntaxFre.VP ;
    V = SyntaxFre.V ;
    Adv = SyntaxFre.Adv ;
    Conj = SyntaxFre.Conj ;
    SpatialRelation = SyntaxFre.Prep ;
    Utt = SyntaxFre.Utt ;
    BasicPhrase = {s : Str} ;

lin
  IndefN_Utt noun = mkUtt (mkNP a_Det noun) ;
  DefN_Utt noun = mkUtt (mkNP the_Det noun) ;
  PredA_Utt noun adjective = mkUtt (mkS (mkCl (mkNP the_Det noun) adjective)) ;
  Sentence_Utt sentence = lin Utt {s = CAPIT ++ (mkUtt sentence).s ++ SOFT_BIND ++ "."} ;
  IndefNP noun = mkNP a_Det noun ;
  DefNP noun = mkNP the_Det noun ;
  CoordNP conjunction left right = mkNP conjunction left right ;
  UseV_VP verb = mkVP verb ;
  AdvVP verbPhrase adverb = mkVP verbPhrase adverb ;
  PastPosS subject verbPhrase = mkS presentTense anteriorAnt positivePol (mkCl subject verbPhrase) ;
  InitialAdvS adverb sentence = G.ExtAdvS adverb sentence ;
  NegPastExistentialS adverb _ noun =
    G.ExtAdvS adverb (mkS pastTense negativePol (E.ExistCN (mkCN noun))) ;
  Destination_Rel = in_Prep ;
  StaticLocation_Rel = in_Prep ;
  Source_Rel = from_Prep ;
  SpatialNP_Adv relation nounPhrase = SyntaxFre.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "Bonjour"} ;
  Leaving_Phrase = {s = "Au revoir"} ;
  Gratitude_Phrase = {s = "Merci"} ;
  ThanksResponse_Phrase = {s = "De rien"} ;
  PoliteAttention_Phrase = {s = "Excusez-moi"} ;
  Apology_Phrase = {s = "Pardon"} ;
  Agreement_Phrase = {s = "Oui"} ;
  Disagreement_Phrase = {s = "Non"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  linref
    N = \noun -> noun.s ! X.Sg ;
    V = \verb -> verb.s ! C.VInfin False ;
    Adv = \adverb -> adverb.s ;
    Conj = \conjunction -> conjunction.s1 ++ conjunction.s2 ;
}
