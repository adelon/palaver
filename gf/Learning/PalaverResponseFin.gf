concrete PalaverResponseFin of PalaverResponse =
  PalaverLexiconFin [N, A, book_N, apple_N, student_N, tired_A, cold_A] **
  open SyntaxFin, (R = ResFin), (S = StemFin), Prelude in {
flags coding=utf8 ;
lincat PolarCase = {question, short, shortNegative, full, negative : Str} ;
  Question, Reply = {s : Str} ;
lin
  Possession noun = response (mkVP have_V2 (mkNP noun)) ;
  Membership noun = response (mkVP (mkNP noun)) ;
  Property adjective = response (mkVP adjective) ;
  Ask c = {s = c.question} ;
  ShortPositive c = {s = c.short} ;
  ShortNegative c = {s = c.shortNegative} ;
  FullPositive c = {s = c.full} ;
  FullNegative c = {s = c.negative} ;
oper
  -- Echo the finite predicate without the understood subject/complement.
  -- The RGL still chooses agreement: minulla on / ei ole, but olen / en ole.
  echo : R.Polarity -> SyntaxFin.VP -> Str = \polarity,vp ->
    let clause = (S.mkClausePlus (\_ -> []) (R.Ag R.Sg R.P1) vp).s ! R.Pres ! R.Simul ! polarity
    in clause.fin ++ clause.inf ;
  response : SyntaxFin.VP -> {question, short, shortNegative, full, negative : Str} = \vp -> {
    question = (mkUtt (mkQS (mkCl (mkNP youSg_Pron) vp))).s ;
    short = echo R.Pos vp ;
    shortNegative = echo R.Neg vp ;
    full = (mkUtt (mkS (mkCl (mkNP i_Pron) vp))).s ;
    negative = (mkUtt (mkS negativePol (mkCl (mkNP i_Pron) vp))).s
  } ;
}
