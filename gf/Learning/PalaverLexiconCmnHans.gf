concrete PalaverLexiconCmnHans of PalaverLexicon = PalaverSyntaxCmnHans ** open (P = ParadigmsChi), (L = LexiconChi) in {
flags coding=utf8 ;
lin
  fox_N = P.mkN "狐狸" "只" ;
  dog_N = P.mkN "狗" "只" ;
  cat_N = P.mkN "猫" "只" ;
  car_N = P.mkN "汽车" "辆" ;
  house_N = P.mkN "房子" "间" ;
  book_N = P.mkN "书" "本" ;
  apple_N = P.mkN "苹果" "个" ;
  red_A = P.colourA "红" ;
  student_N = L.student_N ;
  tired_A = P.mkA "累" ;
  come_V = L.come_V ;
  work_V = P.mkV "工作" ;
  cold_A = P.mkA "冷" ;
  Greeting_Phrase = {s = "你好"} ;
  Leaving_Phrase = {s = "再见"} ;
  Gratitude_Phrase = {s = "谢谢"} ;
  ThanksResponse_Phrase = {s = "不客气"} ;
  PoliteAttention_Phrase = {s = "请问"} ;
  Apology_Phrase = {s = "对不起"} ;
  fetch_V2 = {rgl = P.mkV2 "拿" ; citation = "拿"} ;
  see_V2 = {rgl = P.mkV2 "看见" ; citation = "看见"} ;
  help_V2 = {rgl = P.mkV2 "帮助" ; citation = "帮助"} ;
  go_V = L.go_V ;
  there_Adv = P.mkAdv "那里" P.placeAdvType ;
}
