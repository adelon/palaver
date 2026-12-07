concrete PalaverLexiconFre of PalaverLexicon = PalaverSyntaxFre ** open (P = ParadigmsFre), (L = LexiconFre) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "renard" P.masculine ;
  dog_N = P.mkN "chien" P.masculine ;
  cat_N = P.mkN "chat" P.masculine ;
  car_N = P.mkN "voiture" P.feminine ;
  house_N = P.mkN "maison" P.feminine ;
  book_N = P.mkN "livre" P.masculine ;
  apple_N = P.mkN "pomme" P.feminine ;
  student_N = L.student_N ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  tired_A = P.mkA "fatigué" ;
  come_V = L.come_V ;
  work_V = P.mkV "travailler" ;
  fetch_V2 = {rgl = P.mkV2 (P.mkV "chercher") ; citation = "chercher"} ;
  see_V2 = {rgl = L.see_V2 ; citation = "voir"} ;
  help_V2 = {rgl = P.mkV2 (P.mkV "aider") ; citation = "aider"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "là" ;
  Greeting_Phrase = {s = "Bonjour"} ;
  Leaving_Phrase = {s = "Au revoir"} ;
  Gratitude_Phrase = {s = "Merci"} ;
  ThanksResponse_Phrase = {s = "De rien"} ;
  PoliteAttention_Phrase = {s = "Excusez-moi"} ;
  Apology_Phrase = {s = "Pardon"} ;
}
