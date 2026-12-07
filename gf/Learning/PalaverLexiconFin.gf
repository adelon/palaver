concrete PalaverLexiconFin of PalaverLexicon = PalaverSyntaxFin ** open (P = ParadigmsFin), (L = LexiconFin) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "kettu" ;
  dog_N = L.dog_N ;
  cat_N = L.cat_N ;
  car_N = L.car_N ;
  house_N = L.house_N ;
  book_N = L.book_N ;
  apple_N = L.apple_N ;
  student_N = L.student_N ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  tired_A = P.mkA "väsynyt" ;
  come_V = L.come_V ;
  work_V = P.mkV "työskennellä" ;
  fetch_V2 = {rgl = P.mkV2 (P.mkV "hakea") ; citation = "hakea"} ;
  see_V2 = {rgl = L.see_V2 ; citation = "nähdä"} ;
  help_V2 = {rgl = P.mkV2 (P.mkV "auttaa") P.partitive ; citation = "auttaa"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "siellä" ;
  Greeting_Phrase = {s = "Hei"} ;
  Leaving_Phrase = {s = "Näkemiin"} ;
  Gratitude_Phrase = {s = "Kiitos"} ;
  ThanksResponse_Phrase = {s = "Ole hyvä"} ;
  PoliteAttention_Phrase = {s = "Anteeksi"} ;
  Apology_Phrase = {s = "Anteeksi"} ;
}
