-- English glosses for the three Swedish example constructions. Lexical
-- meanings reuse the English resource; grammatical labels describe Swedish.
concrete PalaverLexiconSweGlossEng of PalaverLexicon = PalaverLexiconEng - [IndefN_Utt, DefN_Utt, PredA_Utt] **
  open SyntaxEng, Prelude in {
lin
  IndefN_Utt noun = lin Utt {s = "INDEF" ++ (mkUtt (mkNP noun)).s} ;
  DefN_Utt noun = lin Utt {s = (mkUtt (mkNP noun)).s ++ BIND ++ "-DEF"} ;
  PredA_Utt noun adjective = lin Utt {
    s = (mkUtt (mkNP noun)).s ++ BIND ++ "-DEF" ++ "be.PRS" ++ (mkUtt (mkAP adjective)).s
  } ;
}
