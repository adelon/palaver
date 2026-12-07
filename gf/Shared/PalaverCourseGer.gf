concrete PalaverCourseGer of PalaverCourse = PalaverGer ** open
  SyntaxGer,
  (E = ExtendGer),
  (P = ParadigmsGer),
  (L = LexiconGer),
  (I = IrregGer),
  (R = ResGer),
  (X = ParamX),
  Prelude
in {
flags coding=utf8 ;

lincat
  -- Fixed story valencies are applied at complementation, avoiding the
  -- cross-product of two arbitrary Prep records in German V3 (3,732,480
  -- argument combinations for ComplTakeV3_VP). Retain full RGL V and NP
  -- values for inflection, agreement and German clause ordering.
  V2 = {rgl : SyntaxGer.V} ;
  V3 = {rgl : SyntaxGer.V} ;
  V2V = {rgl : SyntaxGer.V} ;
  VS = {rgl : SyntaxGer.V} ;
  Pron = {rgl : SyntaxGer.NP} ;
  Prep = SyntaxGer.Prep ;
  Subj = SyntaxGer.Subj ;
  ObjectCase = {marker : Bool} ;
  SubjectPerson = {subject : SyntaxGer.NP} ;
  NPList = SyntaxGer.ListNP ;

oper
  mainSentence : SyntaxGer.S -> Str = \sentence -> sentence.s ! R.Main ;

lin
  fox_N = P.mkN "Fuchs" "Füchse" P.masculine ;
  dog_N = P.mkN "Hund" "Hunde" P.masculine ;
  cat_N = P.mkN "Katze" "Katzen" P.feminine ;
  car_N = P.mkN "Auto" "Autos" P.neuter ;
  house_N = P.mkN "Haus" "Häuser" P.neuter ;
  book_N = P.mkN "Buch" "Bücher" P.neuter ;
  apple_N = P.mkN "Apfel" "Äpfel" P.masculine ;
  red_A = P.mkA "rot" ;
  cold_A = P.mkA "kalt" ;
  once_Adv = P.mkAdv "einmal" ;
  rooster_N = P.mkN "Hahn" "Hähne" P.masculine ;
  hen_N = P.mkN "Henne" "Hennen" P.feminine ;
  go_V = L.go_V ;
  sauna_N = P.mkN "Sauna" "Saunen" P.feminine ;
  there_Adv = P.mkAdv "dort" ;
  be_V = I.sein_V ;
  water_N = L.water_N ;
  and_Conj = rglAndConj ;
  but_Conj = lin Conj {s1 = [] ; s2 = "aber" ; n = X.Sg} ;
  command_V2V = {rgl = (P.mkV "befehlen" "befiehlt" "befahl" "beföhle" "befohlen")} ;
  fetch_V2 = {rgl = (P.mkV "holen")} ;
  self_Adv = P.mkAdv "selbst" ;
  hit_V2 = {rgl = I.gießen_V} ;
  steam_N = P.mkN "Aufguss" "Aufgüsse" P.masculine ;
  rise_V = P.seinV I.steigen_V ;
  bench_N = P.mkN "Bank" "Bänke" P.feminine ;
  toPerson_Prep = P.zu_Prep ;
  well_N = P.mkN "Brunnen" "Brunnen" P.masculine ;
  say_V = P.mkV "sagen" ;
  good_A = P.mkA "gut" ;
  dear_A = P.mkA "lieb" ;
  beautiful_A = P.mkA "schön" ;
  i_Pron = {rgl = mkNP SyntaxGer.i_Pron} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = {rgl = I.geben_V} ;
  give_V3 = {rgl = I.geben_V} ;
  bring_V2 = {rgl = I.bringen_V} ;
  bring_V3 = {rgl = I.bringen_V} ;
  cup_N = P.mkN "Becher" "Becher" P.masculine ;
  bog_N = P.mkN "Moor" "Moore" P.neuter ;
  iron_N = P.mkN "Eisen" "Eisen" P.neuter ;
  smith_N = P.mkN "Schmied" "Schmiede" P.masculine ;
  awl_N = P.mkN "Ahle" "Ahlen" P.feminine ;
  cobbler_N = P.mkN "Schuster" "Schuster" P.masculine ;
  shoe_N = P.mkN "Schuh" "Schuhe" P.masculine ;
  hostess_N = P.mkN "Wirtin" "Wirtinnen" P.feminine ;
  take_V3 = {rgl = I.bringen_V} ;
  meanwhile_Adv = P.mkAdv "inzwischen" ;
  die_V = P.seinV I.sterben_V ;
  know_VS = {rgl = I.wissen_V} ;
  this_Pron = {rgl = mkNP this_Quant} ;
  if_Subj = SyntaxGer.if_Subj ;

  oldMan_N = P.mkN "Greis" "Greise" P.masculine ;
  mitten_N = P.mkN "Fausthandschuh" "Fausthandschuhe" P.masculine ;
  tinyMouse_N = P.mkN "Mäuschen" "Mäuschen" P.neuter ;
  mouse_N = P.mkN "Maus" "Mäuse" P.feminine ;
  tinyMouseName_N = P.mkN "Winzige Maus" "Winzige Mäuse" P.feminine ;
  littleFrog_N = P.mkN "Fröschchen" "Fröschchen" P.neuter ;
  littleFrogName_N = P.mkN "Kleiner Frosch" "Kleine Frösche" P.masculine ;
  quickHare_N = P.mkN "schneller Hase" "schnelle Hasen" P.masculine ;
  quickHareName_N = P.mkN "Schneller Hase" "Schnelle Hasen" P.masculine ;
  sisterFoxName_N = P.mkN "Schwester Fuchs" "Schwestern Fuchs" P.feminine ;
  wolf_N = P.mkN "Wolf" "Wölfe" P.masculine ;
  brotherWolfName_N = P.mkN "Bruder Wolf" "Brüder Wolf" P.masculine ;
  bear_N = P.mkN "Bär" "Bären" P.masculine ;
  bigBearName_N = P.mkN "Großer Bär" "Große Bären" P.masculine ;
  boar_N = P.mkN "Wildschwein" "Wildschweine" P.neuter ;
  proudBoarName_N = P.mkN "Stolzes Wildschwein" "Stolze Wildschweine" P.neuter ;
  hunter_N = P.mkN "Jäger" "Jäger" P.masculine ;
  animal_N = P.mkN "Tier" "Tiere" P.neuter ;
  pelt_N = P.mkN "Fell" "Felle" P.neuter ;
  oneDay_Adv = P.mkAdv "eines Tages" ;
  then_Adv = P.mkAdv "dann" ;
  so_Adv = P.mkAdv "also" ;
  now_Adv = P.mkAdv "nun" ;
  togetherInside_Adv = P.mkAdv "gemeinsam darin" ;
  suddenly_Adv = P.mkAdv "plötzlich" ;
  everywhere_Adv = P.mkAdv "überall" ;
  comeBy_V = P.seinV (P.prefixV "vorbei" I.kommen_V) ;
  hopBy_V = P.seinV (P.prefixV "vorbei" (P.mkV "hüpfen")) ;
  runBy_V = P.seinV (P.prefixV "vorbei" I.laufen_V) ;
  walkBy_V = P.seinV (P.prefixV "vorbei" I.gehen_V) ;
  sitDown_V = P.reflV (P.mkV "setzen") P.accusative ;
  sit_V = I.sitzen_V ;
  lose_V2 = {rgl = I.verlieren_V} ;
  climbInto_V2 = {rgl = P.mkV "betreten" "betritt" "betrat" "beträte" "betreten"} ;
  see_V2 = {rgl = I.sehen_V} ;
  fireAt_V2 = {rgl = P.mkV "beschießen" "beschießt" "beschoss" "beschösse" "beschossen"} ;
  he_Pron = {rgl = mkNP SyntaxGer.he_Pron} ;
  InanimatePronNP noun = mkNP (case noun.g of {
    R.Masc => SyntaxGer.he_Pron ; R.Fem => SyntaxGer.she_Pron ; R.Neutr => SyntaxGer.it_Pron
    }) ;

  BareNP noun = mkNP noun ;
  ThisNP noun = mkNP this_Quant noun ;
  BaseNPList first second = mkListNP first second ;
  ConsNPList first rest = mkListNP first rest ;
  ConjNPList conjunction values = mkNP conjunction values ;
  PresentPredNP_S subject complement = mkS presentTense positivePol (mkCl subject complement) ;
  InitialPastExistentialS adverb nounPhrase = mkS adverb (mkS pastTense positivePol (mkCl nounPhrase)) ;
  InitialPastExistentialAdvS initial nounPhrase trailing = lin S {
    s = \\_ => initial.s ++ "lagen" ++ trailing.s ++ (mkUtt nounPhrase).s
    } ;
  SeeMittenMoving_S subject = lin S {
    s = \\_ => (mkUtt subject).s ++ "sah" ++ SOFT_BIND ++ "," ++ "wie sich der Fausthandschuh bewegte"
    } ;
  WhoIn_Utt container = lin Utt {
    s = CAPIT ++ (mkUtt (mkQS presentTense positivePol (mkQCl who_IP (SyntaxGer.mkAdv (P.mkPrep "in" P.dative) container)))).s ++ SOFT_BIND ++ "?"
    } ;
  WhoAreYou_Utt = lin Utt {s = "Wer bist du" ++ SOFT_BIND ++ "?"} ;
  CanIComeInToo_Utt = lin Utt {s = "Kann ich auch hereinkommen" ++ SOFT_BIND ++ "?"} ;
  YesComeIn_Utt = lin Utt {s = "Ja" ++ SOFT_BIND ++ "." ++ "Komm herein" ++ SOFT_BIND ++ "."} ;
  NP_Utt nounPhrase = lin Utt {s = CAPIT ++ (mkUtt nounPhrase).s ++ SOFT_BIND ++ "."} ;
  Concat_Utt first second = lin Utt {s = first.s ++ second.s} ;
  Grunt_Utt = lin Utt {s = "Grunz" ++ SOFT_BIND ++ "," ++ "grunz" ++ SOFT_BIND ++ "," ++ "grunz" ++ SOFT_BIND ++ "!"} ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP aPl_Det noun ;
  DefPluralNP noun = mkNP thePl_Det noun ;
  PrepNP_Adv prep nounPhrase = SyntaxGer.mkAdv prep nounPhrase ;
  ComplV2_VP verb _ object = mkVP (P.mkV2 verb.rgl) object ;
  ClimbInto_VP object = mkVP (P.mkV2 (P.mkV "klettern") (P.mkPrep "in" P.accusative)) object ;
  ComplV3_VP verb _ object recipient = mkVP (P.accdatV3 verb.rgl) recipient object ;
  ComplTakeV3_VP verb _ object destination = mkVP (P.dirV3 verb.rgl P.zu_Prep) object destination ;
  ComplV2V_VP verb addressee embedded _ object = mkVP (P.mkV2V verb.rgl P.datPrep) addressee (mkVP (P.mkV2 embedded.rgl) object) ;
  TransferToAddressee_VP verb = mkVP (P.accdatV3 verb.rgl) (mkNP youSg_Pron) (mkNP SyntaxGer.it_Pron) ;
  VerbInitialPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricAdvPastS subject adverb verbPhrase =
    mkS adverb (mkS pastTense positivePol (mkCl subject verbPhrase)) ;
  PresentProDropS person verbPhrase = mkS presentTense positivePol (mkCl person.subject verbPhrase) ;
  ConditionalS condition conjunction consequence = lin S {
    s = \\_ => mainSentence condition ++ SOFT_BIND ++ "," ++ conjunction.s ++ consequence.s ! R.Sub
    } ;
  CoordS conjunction left right = mkS conjunction (mkListS left right) ;
  CommaS left right = lin S {
    s = \\_ => mainSentence left ++ SOFT_BIND ++ "," ++ mainSentence right
    } ;
  SemicolonS left right = lin S {
    s = \\_ => mainSentence left ++ SOFT_BIND ++ ";" ++ mainSentence right
    } ;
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
    knowledge : SyntaxGer.AP = E.PresPartAP (mkVP (P.mkVS know_VS.rgl)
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
  ExternalDestination_Rel = P.zu_Prep ;
  ExternalStaticLocation_Rel = P.bei_Prep ;
  ExternalSource_Rel = P.mkPrep "von" P.dative ;

linref
  Pron = \pronoun -> (mkUtt pronoun.rgl).s ;
  V2 = \verb -> verb.rgl.s ! R.VInf False ;
  V3 = \verb -> verb.rgl.s ! R.VInf False ;
  V2V = \verb -> verb.rgl.s ! R.VInf False ;
  VS = \verb -> verb.rgl.s ! R.VInf False ;
  Prep = \prep -> prep.s ! R.CPl ;
  Subj = \subj -> subj.s ;
}
