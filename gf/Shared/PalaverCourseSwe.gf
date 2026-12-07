concrete PalaverCourseSwe of PalaverCourse = PalaverSwe ** open
  SyntaxSwe,
  (E = ExtendSwe),
  (P = ParadigmsSwe),
  (L = LexiconSwe),
  (C = CommonScand),
  Prelude
in {
flags coding=utf8 ;

lincat
  V2 = SyntaxSwe.V2 ;
  V3 = SyntaxSwe.V3 ;
  V2V = SyntaxSwe.V2V ;
  VS = SyntaxSwe.VS ;
  Pron = {rgl : SyntaxSwe.NP} ;
  Prep = SyntaxSwe.Prep ;
  Subj = SyntaxSwe.Subj ;
  ObjectCase = {marker : Bool} ;
  SubjectPerson = {subject : SyntaxSwe.NP} ;

oper
  mainSentence : SyntaxSwe.S -> Str = \sentence -> sentence.s ! C.Main ;

lin
  fox_N = P.mkN "räv" "rävar" ;
  dog_N = P.mkN "hund" "hundar" ;
  cat_N = P.mkN "katt" "katter" ;
  car_N = P.mkN "bil" "bilar" ;
  house_N = P.mkN "hus" "huset" "hus" "husen" P.neutrum ;
  book_N = P.mkN "bok" "boken" "böcker" "böckerna" P.utrum ;
  apple_N = P.mkN "äpple" "äpplet" "äpplen" "äpplena" P.neutrum ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  once_Adv = P.mkAdv "en gång" ;
  rooster_N = P.mkN "tupp" "tuppar" ;
  hen_N = P.mkN "höna" "hönor" ;
  go_V = L.go_V ;
  sauna_N = P.mkN "bastu" "bastun" "bastur" "basturna" P.utrum ;
  there_Adv = P.mkAdv "där" ;
  be_V = P.mkV "vara" "är" "var" "var" "varit" "varit" ;
  water_N = L.water_N ;
  and_Conj = rglAndConj ;
  but_Conj = lin Conj {s1 = [] ; s2 = "men" ; n = C.Sg ; isDiscont = False} ;
  command_V2V = P.mkV2V (P.mkV "befalla" "befallde" "befallt") ;
  fetch_V2 = P.mkV2 (P.mkV "hämta") ;
  self_Adv = P.mkAdv "själv" ;
  hit_V2 = P.mkV2 (P.mkV "kasta") ;
  steam_N = P.mkN "ånga" "ångor" ;
  rise_V = P.mkV "kliva" "klev" "klivit" ;
  bench_N = P.mkN "lav" "lavar" ;
  toPerson_Prep = P.mkPrep "till" ;
  well_N = P.mkN "brunn" "brunnar" ;
  say_V = P.mkV "säga" "sade" "sagt" ;
  good_A = P.mkA "god" "gott" "goda" "bättre" "bäst" ;
  dear_A = P.mkA "kär" ;
  beautiful_A = P.mkA "vacker" ;
  i_Pron = {rgl = mkNP SyntaxSwe.i_Pron} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = P.mkV2 (P.mkV "ge" "gav" "gett") ;
  give_V3 = P.mkV3 (P.mkV "ge" "gav" "gett") ;
  bring_V2 = P.mkV2 (P.mkV "föra" "förde" "fört") ;
  bring_V3 = P.mkV3 (P.mkV "föra" "förde" "fört") ;
  cup_N = P.mkN "kopp" "koppar" ;
  bog_N = P.mkN "myr" "myrar" ;
  iron_N = P.mkN "järn" "järnet" "järn" "järnen" P.neutrum ;
  smith_N = P.mkN "smed" "smeder" ;
  awl_N = P.mkN "syl" "sylar" ;
  cobbler_N = P.mkN "skomakare" "skomakare" ;
  shoe_N = P.mkN "sko" "skor" ;
  hostess_N = P.mkN "värdinna" "värdinnor" ;
  take_V3 = P.mkV3 (P.mkV "föra" "förde" "fört") to_Prep ;
  meanwhile_Adv = P.mkAdv "under tiden" ;
  die_V = P.mkV "dö" "dog" "dött" ;
  know_VS = P.mkVS (P.mkV "veta" "visste" "vetat") ;
  this_Pron = {rgl = mkNP this_Quant} ;
  if_Subj = SyntaxSwe.if_Subj ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP aPl_Det noun ;
  DefPluralNP noun = mkNP thePl_Det noun ;
  PrepNP_Adv prep nounPhrase = SyntaxSwe.mkAdv prep nounPhrase ;
  ComplV2_VP verb _ object = mkVP verb object ;
  ComplV3_VP verb _ object recipient = mkVP verb recipient object ;
  ComplTakeV3_VP verb _ object destination = mkVP verb object destination ;
  ComplV2V_VP verb addressee embedded _ object = mkVP verb addressee (mkVP embedded object) ;
  TransferToAddressee_VP verb = let base = lin V {s = verb.s ; part = verb.part ; vtype = verb.vtype} in
    mkVP (P.mkV3 base P.noPrep to_Prep) (mkNP SyntaxSwe.it_Pron) (mkNP youSg_Pron) ;
  VerbInitialPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricAdvPastS subject adverb verbPhrase =
    mkS adverb (mkS pastTense positivePol (mkCl subject verbPhrase)) ;
  PresentProDropS person verbPhrase = mkS presentTense positivePol (mkCl person.subject verbPhrase) ;
  ConditionalS condition conjunction consequence = lin S {
    s = \\_ => mainSentence condition ++ SOFT_BIND ++ "," ++ conjunction.s ++ consequence.s ! C.Sub
    } ;
  CoordS conjunction left right = mkS conjunction (mkListS left right) ;
  CommaS left right = lin S {s = \\_ => mainSentence left ++ SOFT_BIND ++ "," ++ mainSentence right} ;
  SemicolonS left right = lin S {s = \\_ => mainSentence left ++ SOFT_BIND ++ ";" ++ mainSentence right} ;
  Exclamation_Utt sentence = lin Utt {s = CAPIT ++ mainSentence sentence ++ SOFT_BIND ++ "!"} ;
  Colon_Utt sentence = lin Utt {s = CAPIT ++ mainSentence sentence ++ SOFT_BIND ++ ":"} ;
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
  KnowingPossessionPastS subject action possessor possessed = let
    knowledge : SyntaxSwe.AP = E.PresPartAP (mkVP know_VS
      (mkS pastTense positivePol (mkCl possessor (mkVP have_V2 possessed))))
    in lin S {s = \\_ => mainSentence (mkS pastTense positivePol (mkCl subject action)) ++ SOFT_BIND ++ "," ++ (mkUtt knowledge).s} ;
  PastPerfectResultS subject _ temporal location resultVerb =
    mkS pastTense anteriorAnt positivePol
      (mkCl subject (mkVP (mkVP (mkVP resultVerb) temporal) location)) ;
  But_Utt conjunction sentence = lin Utt {
    s = CAPIT ++ conjunction.s2 ++ mainSentence sentence ++ SOFT_BIND ++ "."
    } ;

  Partitive_Object = {marker = False} ;
  Total_Object = {marker = True} ;
  FirstSingular_Person = {subject = mkNP i_Pron} ;
  SecondSingular_Person = {subject = mkNP youSg_Pron} ;
  ThirdSingular_Person = {subject = mkNP he_Pron} ;
  ExternalDestination_Rel = to_Prep ;
  ExternalStaticLocation_Rel = P.mkPrep "vid" ;
  ExternalSource_Rel = from_Prep ;

linref
  Pron = \pronoun -> (mkUtt pronoun.rgl).s ;
  V2 = \verb -> verb.s ! C.VI (C.VInfin C.Act) ;
  V3 = \verb -> verb.s ! C.VI (C.VInfin C.Act) ;
  V2V = \verb -> verb.s ! C.VI (C.VInfin C.Act) ;
  VS = \verb -> verb.s ! C.VI (C.VInfin C.Act) ;
  Prep = \prep -> prep.s ;
  Subj = \subj -> subj.s ;
}
