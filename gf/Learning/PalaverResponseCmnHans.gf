concrete PalaverResponseCmnHans of PalaverResponse =
  PalaverLexiconCmnHans [N, A, book_N, apple_N, student_N, tired_A, cold_A] **
  open SyntaxChi, (P = ParadigmsChi), (R = ResChi), Prelude in {
flags coding=utf8 ;
lincat PolarCase = {question, short, shortNegative, full, negative : Str} ;
  Question, Reply = {s : Str} ;
lin
  Possession noun = response (mkVP have_V2 (mkNP noun)) have_V2.s ;
  Membership noun = response (mkVP (mkNP noun)) R.copula.s ;
  Property adjective =
    let positive = mkAP (P.mkAdA "很") (mkAP adjective) in
    response (stative (mkAP adjective)) (positive.s ! R.Pred) ** {
      full = (mkUtt (mkS (mkCl (mkNP i_Pron) (stative positive)))).s
    } ;
  Ask c = {s = c.question} ;
  ShortPositive c = {s = c.short} ;
  ShortNegative c = {s = c.shortNegative} ;
  FullPositive c = {s = c.full} ;
  FullNegative c = {s = c.negative} ;
oper
  -- RGL CompAP adds 是...的. These questions and replies instead use genuine
  -- stative VPs. 很 supports the positive reply, not the question or negation.
  stative : SyntaxChi.AP -> SyntaxChi.VP = \a ->
    mkVP (lin V (R.nocopula ** {s = a.s ! R.Pred ; sn = a.s ! R.Pred})) ;
  -- Present-tense positive questions; the addressee becomes the reply's speaker.
  -- Grammatical choices are resolved before keeping these final utterances.
  response : SyntaxChi.VP -> Str -> {question, short, shortNegative, full, negative : Str} = \vp,echo -> {
    question = (mkUtt (mkQS (mkCl (mkNP youSg_Pron) vp))).s ;
    short = echo ;
    shortNegative = R.useVerb vp.verb ! R.Neg ! R.APlain ;
    full = (mkUtt (mkS (mkCl (mkNP i_Pron) vp))).s ;
    negative = (mkUtt (mkS negativePol (mkCl (mkNP i_Pron) vp))).s
  } ;
}
