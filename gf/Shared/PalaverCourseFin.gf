concrete PalaverCourseFin of PalaverCourse = PalaverFin ** open
  SyntaxFin,
  (P = ParadigmsFin),
  (L = LexiconFin),
  ResFin,
  PalaverStoryFin,
  Prelude
in {
flags coding=utf8 ;

lincat
  V2 = {rgl : SyntaxFin.V} ;
  V3 = {rgl : SyntaxFin.V} ;
  V2V = {rgl : SyntaxFin.V} ;
  VS = {rgl : SyntaxFin.V} ;
  Pron = {rgl : SyntaxFin.NP} ;
  Prep = SyntaxFin.Prep ;
  Subj = SyntaxFin.Subj ;
  ObjectCase = {prep : SyntaxFin.Prep} ;
  SubjectPerson = {agr : Agr} ;

lin
  fox_N = P.mkN "kettu" ;
  dog_N = L.dog_N ;
  cat_N = L.cat_N ;
  car_N = L.car_N ;
  house_N = L.house_N ;
  book_N = L.book_N ;
  apple_N = L.apple_N ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  once_Adv = P.mkAdv "kerran" ;
  rooster_N = P.mkN "kukko" ;
  hen_N = P.mkN "kana" ;
  go_V = L.go_V ;
  sauna_N = P.mkN "sauna" ;
  there_Adv = P.mkAdv "siellä" ;
  be_V = P.mkV "olla" ;
  water_N = L.water_N ;
  and_Conj = rglAndConj ;
  but_Conj = lin Conj {s1 = [] ; s2 = "mutta" ; n = Sg} ;
  command_V2V = {rgl = P.mkV "käskeä"} ;
  fetch_V2 = {rgl = P.mkV "hakea"} ;
  self_Adv = P.mkAdv "itse" ;
  hit_V2 = {rgl = P.mkV "lyödä"} ;
  steam_N = P.mkN "löyly" ;
  rise_V = P.mkV "nousta" ;
  bench_N = P.mkN "lava" ;
  toPerson_Prep = P.postGenPrep "luo" ;
  well_N = P.mkN "kaivo" ;
  say_V = P.mkV "sanoa" ;
  good_A = L.good_A ;
  dear_A = P.mkA "armas" ;
  beautiful_A = L.beautiful_A ;
  i_Pron = {rgl = mkNP SyntaxFin.i_Pron} ;
  MentionedNP _ = UsePronNP this_Pron ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = {rgl = P.mkV "antaa" "annan" "antoi"} ;
  give_V3 = {rgl = P.mkV "antaa" "annan" "antoi"} ;
  bring_V2 = {rgl = P.mkV "tuoda"} ;
  bring_V3 = {rgl = P.mkV "tuoda"} ;
  cup_N = P.mkN "kippo" ;
  bog_N = P.mkN "suo" ;
  iron_N = P.mkN "rauta" ;
  smith_N = P.mkN "seppä" ;
  awl_N = P.mkN "naskali" ;
  cobbler_N = P.mkN "suutari" ;
  shoe_N = P.mkN "kenkä" ;
  hostess_N = P.mkN "emäntä" ;
  take_V3 = {rgl = P.mkV "viedä"} ;
  meanwhile_Adv = P.mkAdv "sillä välin" ;
  die_V = P.mkV "kuolla" ;
  know_VS = {rgl = P.mkV "tietää"} ;
  this_Pron = {rgl = mkNP this_Quant} ;
  if_Subj = SyntaxFin.if_Subj ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP aPl_Det noun ;
  DefPluralNP noun = mkNP thePl_Det noun ;
  PrepNP_Adv prep nounPhrase = SyntaxFin.mkAdv prep nounPhrase ;
  ComplV2_VP verb objectCase object = mkVP (P.mkV2 verb.rgl objectCase.prep) object ;
  ComplV3_VP verb objectCase object recipient =
    mkVP (P.mkV3 verb.rgl (P.casePrep P.allative) objectCase.prep) recipient object ;
  ComplTakeV3_VP verb objectCase object destination =
    mkVP (P.mkV3 verb.rgl objectCase.prep (P.casePrep P.allative)) object destination ;
  ComplV2V_VP verb addressee embedded objectCase object =
    mkVP
      (P.mkV2V verb.rgl (P.casePrep P.genitive))
      addressee
      (mkVP (P.mkV2 embedded.rgl objectCase.prep) object) ;
  TransferToAddressee_VP verb = mkVP verb.rgl ;
  VerbInitialPastS subject verbPhrase = verbInitialPastS subject verbPhrase ;
  AnaphoricPastS subject verbPhrase = proDropPastS subject.a verbPhrase ;
  AnaphoricAdvPastS subject adverb verbPhrase = lin S {
    s = adverb.s ++ (proDropPastS subject.a verbPhrase).s
    } ;
  PresentProDropS person verbPhrase = proDropPresentS person.agr verbPhrase ;
  ConditionalS condition conjunction consequence = lin S {
    s = condition.s ++ SOFT_BIND ++ "," ++ conjunction.s ++ consequence.s
    } ;
  CoordS conjunction left right = mkS conjunction (mkListS left right) ;
  CommaS left right = lin S {s = left.s ++ SOFT_BIND ++ "," ++ right.s} ;
  SemicolonS left right = lin S {s = left.s ++ SOFT_BIND ++ ";" ++ right.s} ;
  Exclamation_Utt sentence = lin Utt {s = CAPIT ++ sentence.s ++ SOFT_BIND ++ "!"} ;
  Colon_Utt sentence = lin Utt {s = CAPIT ++ sentence.s ++ SOFT_BIND ++ ":"} ;
  AddressImp_Utt adjective1 noun1 adjective2 noun2 verbPhrase = lin Utt {
    s =
      CAPIT ++ (mkUtt (mkNP (mkCN adjective1 noun1))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkNP (mkCN adjective2 noun2))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkImp verbPhrase)).s ++ SOFT_BIND ++ "!"
    } ;
  AddressImpPeriod_Utt adjective1 noun1 adjective2 noun2 verbPhrase = lin Utt {
    s =
      CAPIT ++ (mkUtt (mkNP (mkCN adjective1 noun1))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkNP (mkCN adjective2 noun2))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkImp verbPhrase)).s ++ SOFT_BIND ++ "."
    } ;
  KnowingPossessionPastS subject action possessor possessed = lin S {
    s = (proDropPastS subject.a action).s ++ SOFT_BIND ++ "," ++
      (inf2InstrPossessionAdv know_VS.rgl possessor be_V possessed).s
    } ;
  PastPerfectResultS subject be temporal location resultVerb =
    pastPerfectResultS subject be temporal location resultVerb ;
  But_Utt conjunction sentence = lin Utt {
    s = CAPIT ++ conjunction.s2 ++ sentence.s ++ SOFT_BIND ++ "."
    } ;

  Partitive_Object = {prep = P.casePrep P.partitive} ;
  Total_Object = {prep = P.accusative} ;
  FirstSingular_Person = {agr = Ag Sg P1} ;
  SecondSingular_Person = {agr = Ag Sg P2} ;
  ThirdSingular_Person = {agr = Ag Sg P3} ;
  ExternalDestination_Rel = P.casePrep P.allative ;
  ExternalStaticLocation_Rel = P.casePrep P.adessive ;
  ExternalSource_Rel = P.casePrep P.ablative ;

linref
  Pron = \pronoun -> (mkUtt pronoun.rgl).s ;
  V2 = \verb -> (mkUtt (mkVP verb.rgl)).s ;
  V3 = \verb -> (mkUtt (mkVP verb.rgl)).s ;
  V2V = \verb -> (mkUtt (mkVP verb.rgl)).s ;
  VS = \verb -> (mkUtt (mkVP verb.rgl)).s ;
  Prep = \prep -> prep.s.p1 ;
  Subj = \subj -> subj.s ;
}
