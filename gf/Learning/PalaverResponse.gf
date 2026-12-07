abstract PalaverResponse = PalaverLexicon [N, A, book_N, apple_N, student_N, tired_A, cold_A] ** {
flags coding=utf8 ; startcat=Question ;
cat PolarCase ; Question ; Reply ;
fun
  Possession : N -> PolarCase ;
  Membership : N -> PolarCase ;
  Property : A -> PolarCase ;
  Ask : PolarCase -> Question ;
  ShortPositive : PolarCase -> Reply ;
  ShortNegative : PolarCase -> Reply ;
  FullPositive : PolarCase -> Reply ;
  FullNegative : PolarCase -> Reply ;
}
