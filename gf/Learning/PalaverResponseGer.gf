concrete PalaverResponseGer of PalaverResponse =
  PalaverLexiconGer [N, A, book_N, apple_N, student_N, tired_A, cold_A] **
  open SyntaxGer, Prelude in {
flags coding=utf8 ;
lincat PolarCase = {question, full, negative : Str} ;
  Question, Reply = {s : Str} ;
lin
  Possession noun = (response (mkVP have_V2 (mkNP a_Det noun))) ** {
    negative = (mkUtt (mkS (mkCl (mkNP i_Pron)
      (mkVP have_V2 (mkNP no_Quant singularNum noun))))).s
  } ;
  Membership noun = response (mkVP (mkCN noun)) ;
  Property adjective = response (mkVP adjective) ;
  Ask c = {s = c.question} ;
  ShortPositive c = yes_Utt ;
  ShortNegative c = no_Utt ;
  FullPositive c = {s = c.full} ;
  FullNegative c = {s = c.negative} ;
oper
  -- The respondent is 'you' in the question and 'I' in the reply.
  response : SyntaxGer.VP -> {question, full, negative : Str} = \vp -> {
    question = (mkUtt (mkQS (mkCl (mkNP youSg_Pron) vp))).s ;
    full = (mkUtt (mkS (mkCl (mkNP i_Pron) vp))).s ;
    negative = (mkUtt (mkS negativePol (mkCl (mkNP i_Pron) vp))).s
  } ;
}
