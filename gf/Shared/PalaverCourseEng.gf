concrete PalaverCourseEng of PalaverCourse = PalaverEng ** open
  SyntaxEng,
  (E = ExtendEng),
  (P = ParadigmsEng),
  (L = LexiconEng),
  (R = ResEng),
  (X = ParamX),
  Prelude
in {
flags coding=utf8 ;

lincat
  V2 = SyntaxEng.V2 ;
  V3 = SyntaxEng.V3 ;
  V2V = SyntaxEng.V2V ;
  VS = SyntaxEng.VS ;
  Pron = {rgl : SyntaxEng.NP} ;
  Prep = SyntaxEng.Prep ;
  Subj = SyntaxEng.Subj ;
  ObjectCase = {marker : Bool} ;
  SubjectPerson = {subject : SyntaxEng.NP} ;
  NPList = SyntaxEng.ListNP ;

lin
  fox_N = P.mkN "fox" ;
  dog_N = P.mkN "dog" ;
  cat_N = P.mkN "cat" ;
  car_N = P.mkN "car" ;
  house_N = P.mkN "house" ;
  book_N = P.mkN "book" ;
  apple_N = P.mkN "apple" ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  once_Adv = P.mkAdv "once" ;
  rooster_N = P.mkN "rooster" ;
  hen_N = P.mkN "hen" ;
  go_V = L.go_V ;
  sauna_N = P.mkN "sauna" ;
  there_Adv = P.mkAdv "there" ;
  be_V = P.mkV "be" "is" "was" "been" "being" ;
  water_N = L.water_N ;
  and_Conj = rglAndConj ;
  but_Conj = lin Conj {s1 = [] ; s2 = "but" ; n = X.Sg} ;
  command_V2V = P.mkV2V (P.mkV "order") P.noPrep (P.mkPrep "to") ;
  fetch_V2 = P.mkV2 (P.mkV "fetch") ;
  self_Adv = P.mkAdv "himself" ;
  hit_V2 = P.mkV2 (P.mkV "throw" "threw" "thrown") ;
  steam_N = P.mkN "steam" "steam" ;
  rise_V = P.mkV "climb" ;
  bench_N = P.mkN "bench" ;
  toPerson_Prep = P.mkPrep "to" ;
  well_N = P.mkN "well" ;
  say_V = P.mkV "say" "said" "said" ;
  good_A = P.mkA "good" ;
  dear_A = P.mkA "dear" ;
  beautiful_A = P.mkA "beautiful" ;
  i_Pron = {rgl = mkNP SyntaxEng.i_Pron} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = P.mkV2 (P.mkV "give" "gave" "given") ;
  give_V3 = P.mkV3 (P.mkV "give" "gave" "given") ;
  bring_V2 = P.mkV2 (P.mkV "bring" "brought" "brought") ;
  bring_V3 = P.mkV3 (P.mkV "bring" "brought" "brought") ;
  cup_N = P.mkN "cup" ;
  bog_N = P.mkN "bog" ;
  iron_N = P.mkN "iron" "iron" ;
  smith_N = P.mkN "smith" ;
  awl_N = P.mkN "awl" ;
  cobbler_N = P.mkN "cobbler" ;
  shoe_N = P.mkN "shoe" ;
  hostess_N = P.mkN "hostess" ;
  take_V3 = P.mkV3 (P.mkV "take" "took" "taken") P.noPrep (P.mkPrep "to") ;
  meanwhile_Adv = P.mkAdv "meanwhile" ;
  die_V = P.mkV "die" "died" "died" ;
  know_VS = P.mkVS (P.mkV "know" "knew" "known") ;
  this_Pron = {rgl = mkNP this_Quant} ;
  if_Subj = SyntaxEng.if_Subj ;

  oldMan_N = P.mkN "old man" "old men" ;
  mitten_N = P.mkN "mitten" ;
  tinyMouse_N = P.mkN "tiny mouse" "tiny mice" ;
  mouse_N = P.mkN "mouse" "mice" ;
  tinyMouseName_N = P.mkN "Tiny Mouse" "Tiny Mice" ;
  littleFrog_N = P.mkN "little frog" ;
  littleFrogName_N = P.mkN "Little Frog" ;
  quickHare_N = P.mkN "quick hare" ;
  quickHareName_N = P.mkN "Quick Hare" ;
  sisterFoxName_N = P.mkN "Sister Fox" "Sister Foxes" ;
  wolf_N = P.mkN "wolf" "wolves" ;
  brotherWolfName_N = P.mkN "Brother Wolf" "Brother Wolves" ;
  bear_N = P.mkN "bear" ;
  bigBearName_N = P.mkN "Big Bear" ;
  boar_N = P.mkN "wild boar" ;
  proudBoarName_N = P.mkN "Proud Boar" ;
  hunter_N = P.mkN "hunter" ;
  animal_N = P.mkN "animal" ;
  pelt_N = P.mkN "pelt" ;
  oneDay_Adv = P.mkAdv "one day" ;
  then_Adv = P.mkAdv "then" ;
  so_Adv = P.mkAdv "so" ;
  now_Adv = P.mkAdv "now" ;
  togetherInside_Adv = P.mkAdv "together inside" ;
  suddenly_Adv = P.mkAdv "suddenly" ;
  everywhere_Adv = P.mkAdv "everywhere" ;
  comeBy_V = P.partV (P.mkV "come" "came" "come") "by" ;
  hopBy_V = P.mkV "come hopping by" "came hopping by" "come hopping by" ;
  runBy_V = P.mkV "come running by" "came running by" "come running by" ;
  walkBy_V = P.mkV "come walking by" "came walking by" "come walking by" ;
  sitDown_V = P.partV (P.mkV "sit" "sat" "sat") "down" ;
  sit_V = P.mkV "sit" "sat" "sat" ;
  lose_V2 = P.mkV2 (P.mkV "lose" "lost" "lost") ;
  climbInto_V2 = P.mkV2 (P.mkV "climb") (P.mkPrep "into") ;
  see_V2 = P.mkV2 (P.mkV "see" "saw" "seen") ;
  fireAt_V2 = P.mkV2 (P.mkV "fire") (P.mkPrep "at") ;
  he_Pron = {rgl = mkNP SyntaxEng.he_Pron} ;
  InanimatePronNP _ = mkNP SyntaxEng.it_Pron ;

  BareNP noun = mkNP noun ;
  ThisNP noun = mkNP this_Quant noun ;
  BaseNPList first second = mkListNP first second ;
  ConsNPList first rest = mkListNP first rest ;
  ConjNPList conjunction values = mkNP conjunction values ;
  PresentPredNP_S subject complement = mkS presentTense positivePol (mkCl subject complement) ;
  InitialPastExistentialS adverb nounPhrase = mkS adverb (mkS pastTense positivePol (mkCl nounPhrase)) ;
  InitialPastExistentialAdvS initial nounPhrase trailing = lin S {
    s = initial.s ++ SOFT_BIND ++ "," ++ (mkS pastTense positivePol (mkCl nounPhrase)).s ++ trailing.s
    } ;
  SeeMittenMoving_S subject = lin S {
    s = (mkUtt subject).s ++ "saw the mitten moving"
    } ;
  WhoIn_Utt container = lin Utt {
    s = CAPIT ++ (mkUtt (mkQS presentTense positivePol (mkQCl who_IP (SyntaxEng.mkAdv in_Prep container)))).s ++ SOFT_BIND ++ "?"
    } ;
  WhoAreYou_Utt = lin Utt {s = "Who are you" ++ SOFT_BIND ++ "?"} ;
  CanIComeInToo_Utt = lin Utt {s = "Can I come in too" ++ SOFT_BIND ++ "?"} ;
  YesComeIn_Utt = lin Utt {s = "Yes" ++ SOFT_BIND ++ "." ++ "Come in" ++ SOFT_BIND ++ "."} ;
  NP_Utt nounPhrase = lin Utt {s = CAPIT ++ (mkUtt nounPhrase).s ++ SOFT_BIND ++ "."} ;
  Concat_Utt first second = lin Utt {s = first.s ++ second.s} ;
  Grunt_Utt = lin Utt {s = "Grunt" ++ SOFT_BIND ++ "," ++ "grunt" ++ SOFT_BIND ++ "," ++ "grunt" ++ SOFT_BIND ++ "!"} ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP aPl_Det noun ;
  DefPluralNP noun = mkNP thePl_Det noun ;
  PrepNP_Adv prep nounPhrase = SyntaxEng.mkAdv prep nounPhrase ;
  ComplV2_VP verb _ object = mkVP verb object ;
  ClimbInto_VP object = mkVP climbInto_V2 object ;
  ComplV3_VP verb _ object recipient = mkVP verb recipient object ;
  ComplTakeV3_VP verb _ object destination = mkVP verb object destination ;
  ComplV2V_VP verb addressee embedded _ object = mkVP verb addressee (mkVP embedded object) ;
  TransferToAddressee_VP verb = let base = lin V {s = verb.s ; isRefl = verb.isRefl ; p = verb.p} in
    mkVP (P.mkV3 base P.noPrep to_Prep) (mkNP SyntaxEng.it_Pron) (mkNP youSg_Pron) ;
  VerbInitialPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricAdvPastS subject adverb verbPhrase =
    mkS pastTense positivePol (mkCl subject (mkVP verbPhrase adverb)) ;
  PresentProDropS person verbPhrase = mkS presentTense positivePol (mkCl person.subject verbPhrase) ;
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
  KnowingPossessionPastS subject action possessor possessed = let
    knowledge : SyntaxEng.AP = E.PresPartAP (mkVP know_VS
      (mkS pastTense positivePol (mkCl possessor (mkVP have_V2 possessed))))
    in lin S {s = (mkS pastTense positivePol (mkCl subject action)).s ++ SOFT_BIND ++ "," ++ (mkUtt knowledge).s} ;
  PastPerfectResultS subject _ temporal location resultVerb =
    mkS pastTense anteriorAnt positivePol
      (mkCl subject (mkVP (mkVP (mkVP resultVerb) temporal) location)) ;
  But_Utt conjunction sentence = lin Utt {
    s = CAPIT ++ conjunction.s2 ++ sentence.s ++ SOFT_BIND ++ "."
    } ;

  Partitive_Object = {marker = False} ;
  Total_Object = {marker = True} ;
  FirstSingular_Person = {subject = mkNP i_Pron} ;
  SecondSingular_Person = {subject = mkNP youSg_Pron} ;
  ThirdSingular_Person = {subject = mkNP he_Pron} ;
  ExternalDestination_Rel = to_Prep ;
  ExternalStaticLocation_Rel = P.mkPrep "at" ;
  ExternalSource_Rel = from_Prep ;

linref
  Pron = \pronoun -> (mkUtt pronoun.rgl).s ;
  V2 = \verb -> verb.s ! R.VInf ;
  V3 = \verb -> verb.s ! R.VInf ;
  V2V = \verb -> verb.s ! R.VInf ;
  VS = \verb -> verb.s ! R.VInf ;
  Prep = \prep -> prep.s ;
  Subj = \subj -> subj.s ;
}
