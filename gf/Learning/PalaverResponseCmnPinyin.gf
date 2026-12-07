concrete PalaverResponseCmnPinyin of PalaverResponse =
  PalaverLexiconCmnPinyin [N, A, book_N, apple_N, student_N, tired_A, cold_A] ** open Prelude in {
flags coding=utf8 ;
lincat PolarCase = {predicate, positive, complement, negative : Str} ;
  Question, Reply = {s : Str} ;
lin
  Possession n = {predicate, positive = "yǒu" ; complement = n.s ; negative = "méi yǒu"} ;
  Membership n = {predicate, positive = "shì" ; complement = n.s ; negative = "bú shì"} ;
  Property a = {predicate = a.s ; positive = "hěn" ++ a.s ; complement = [] ; negative = a.neg ++ a.s} ;
  Ask c = {s = "nǐ" ++ c.predicate ++ c.complement ++ "ma"} ;
  ShortPositive c = {s = c.positive} ;
  ShortNegative c = {s = c.negative} ;
  FullPositive c = {s = "wǒ" ++ c.positive ++ c.complement} ;
  FullNegative c = {s = "wǒ" ++ c.negative ++ c.complement} ;
}
