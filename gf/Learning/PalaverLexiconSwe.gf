concrete PalaverLexiconSwe of PalaverLexicon = PalaverSyntaxSwe ** open (P = ParadigmsSwe), (L = LexiconSwe) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "räv" "rävar" ;
  dog_N = P.mkN "hund" "hundar" ;
  cat_N = P.mkN "katt" "katter" ;
  car_N = P.mkN "bil" "bilar" ;
  house_N = P.mkN "hus" "huset" "hus" "husen" P.neutrum ;
  book_N = P.mkN "bok" "boken" "böcker" "böckerna" P.utrum ;
  apple_N = P.mkN "äpple" "äpplet" "äpplen" "äpplena" P.neutrum ;
  red_A = L.red_A ;
  student_N = P.mkN "student" "studenter" ;
  tired_A = P.mkA "trött" ;
  come_V = L.come_V ;
  work_V = P.mkV "arbeta" ;
  cold_A = L.cold_A ;
  Greeting_Phrase = {s = "Hej"} ;
  Leaving_Phrase = {s = "Hej då"} ;
  Gratitude_Phrase = {s = "Tack"} ;
  ThanksResponse_Phrase = {s = "Varsågod"} ;
  PoliteAttention_Phrase = {s = "Ursäkta"} ;
  Apology_Phrase = {s = "Förlåt"} ;
  fetch_V2 = {rgl = P.mkV2 (P.mkV "hämta") ; citation = "hämta"} ;
  see_V2 = {rgl = L.see_V2 ; citation = "se"} ;
  help_V2 = {rgl = P.mkV2 (P.mkV "hjälpa" "hjälpte" "hjälpt") ; citation = "hjälpa"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "där" ;
}
