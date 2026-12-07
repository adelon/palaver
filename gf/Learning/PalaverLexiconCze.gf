concrete PalaverLexiconCze of PalaverLexicon = PalaverSyntaxCze ** open (P = ParadigmsCze), (L = LexiconCze) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "liška" "lišky" P.feminine ;
  dog_N = P.mkN "pes" "psa" P.mascAnimate ;
  cat_N = P.mkN "kočka" "kočky" P.feminine ;
  car_N = P.mkN "auto" "auta" P.neuter ;
  house_N = P.mkN "dům" "domu" P.mascInanimate ;
  book_N = P.mkN "kniha" "knihy" P.feminine ;
  apple_N = P.mkN "jablko" "jablka" P.neuter ;
  student_N = P.mkN "student" "studenta" P.mascAnimate ;
  red_A = P.mkA "červený" ;
  cold_A = P.mkA "studený" ;
  tired_A = P.mkA "unavený" ;
  come_V = P.mkV "přicházet" "přicházím" "přicházíš" "přichází" "přicházíme" "přicházíte" "přicházejí" "přicházel" "přicházeli" "přicházej" "přicházejme" "přicházejte" ;
  work_V = P.kupovatV "pracovat" ;
  fetch_V2 = {rgl = P.mkV2 (P.mkV "přinést" "přinesu" "přineseš" "přinese" "přineseme" "přinesete" "přinesou" "přinesl" "přinesli" "přines" "přinesme" "přineste") ; citation = "přinést"} ;
  see_V2 = {rgl = P.mkV2 (P.mkV "vidět" "vidím" "vidíš" "vidí" "vidíme" "vidíte" "vidí" "viděl" "viděli" "viď" "viďme" "viďte") ; citation = "vidět"} ;
  help_V2 = {rgl = P.mkV2 (P.mkV "pomáhat" "pomáhám" "pomáháš" "pomáhá" "pomáháme" "pomáháte" "pomáhají" "pomáhal" "pomáhali" "pomáhej" "pomáhejme" "pomáhejte") P.dative ; citation = "pomáhat"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "tam" ;
  Greeting_Phrase = {s = "Dobrý den"} ;
  Leaving_Phrase = {s = "Na shledanou"} ;
  Gratitude_Phrase = {s = "Děkuji"} ;
  ThanksResponse_Phrase = {s = "Není zač"} ;
  PoliteAttention_Phrase = {s = "Promiňte"} ;
  Apology_Phrase = {s = "Omlouvám se"} ;
}
