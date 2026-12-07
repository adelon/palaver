concrete PalaverLexiconGer of PalaverLexicon = PalaverSyntaxGer ** open (P = ParadigmsGer), (L = LexiconGer) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "Fuchs" "Füchse" P.masculine ;
  dog_N = P.mkN "Hund" "Hunde" P.masculine ;
  cat_N = P.mkN "Katze" "Katzen" P.feminine ;
  car_N = P.mkN "Auto" "Autos" P.neuter ;
  house_N = P.mkN "Haus" "Häuser" P.neuter ;
  book_N = P.mkN "Buch" "Bücher" P.neuter ;
  apple_N = P.mkN "Apfel" "Äpfel" P.masculine ;
  red_A = P.mkA "rot" ;
  student_N = P.mkN "Student" "Studenten" P.masculine ;
  tired_A = P.mkA "müde" ;
  come_V = L.come_V ;
  work_V = P.mkV "arbeiten" ;
  cold_A = P.mkA "kalt" ;
  Greeting_Phrase = {s = "Hallo"} ;
  Leaving_Phrase = {s = "Auf Wiedersehen"} ;
  Gratitude_Phrase = {s = "Danke"} ;
  ThanksResponse_Phrase = {s = "Gerne"} ;
  PoliteAttention_Phrase = {s = "Entschuldigung"} ;
  Apology_Phrase = {s = "Entschuldigung"} ;
  fetch_V2 = {rgl = P.mkV2 (P.mkV "holen") ; citation = "holen"} ;
  see_V2 = {rgl = L.see_V2 ; citation = "sehen"} ;
  help_V2 = {rgl = P.mkV2 (P.mkV "helfen" "hilft" "half" "hälfe" "geholfen") P.datPrep ; citation = "helfen"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "dort" ;
}
