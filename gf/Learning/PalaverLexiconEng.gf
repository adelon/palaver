concrete PalaverLexiconEng of PalaverLexicon = PalaverSyntaxEng ** open (P = ParadigmsEng), (L = LexiconEng) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "fox" ;
  dog_N = P.mkN "dog" ;
  cat_N = P.mkN "cat" ;
  car_N = P.mkN "car" ;
  house_N = P.mkN "house" ;
  book_N = P.mkN "book" ;
  apple_N = P.mkN "apple" ;
  red_A = L.red_A ;
  student_N = L.student_N ;
  tired_A = P.mkA "tired" ;
  come_V = L.come_V ;
  work_V = P.mkV "work" ;
  cold_A = L.cold_A ;
  Greeting_Phrase = {s = "Hello"} ;
  Leaving_Phrase = {s = "Goodbye"} ;
  Gratitude_Phrase = {s = "Thank you"} ;
  ThanksResponse_Phrase = {s = "You’re welcome"} ;
  PoliteAttention_Phrase = {s = "Excuse me"} ;
  Apology_Phrase = {s = "Sorry"} ;
  fetch_V2 = {rgl = P.mkV2 "fetch" ; citation = "fetch"} ;
  see_V2 = {rgl = L.see_V2 ; citation = "see"} ;
  help_V2 = {rgl = P.mkV2 "help" ; citation = "help"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "there" ;
}
