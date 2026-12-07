concrete PalaverCourseFre of PalaverCourse = PalaverFre ** open
  SyntaxFre,
  (E = ExtendFre),
  (C = CommonRomance),
  (P = ParadigmsFre),
  (L = LexiconFre),
  (I = IrregFre),
  (R = ResFre),
  (X = ParamX),
  Prelude
in {
flags coding=utf8 ;

lincat
  V2 = SyntaxFre.V2 ;
  V3 = SyntaxFre.V3 ;
  V2V = SyntaxFre.V2V ;
  VS = SyntaxFre.VS ;
  Pron = {rgl : SyntaxFre.NP} ;
  Prep = SyntaxFre.Prep ;
  Subj = SyntaxFre.Subj ;
  ObjectCase = {marker : Bool} ;
  SubjectPerson = {subject : SyntaxFre.NP} ;
  NPList = SyntaxFre.ListNP ;

lin
  fox_N = P.mkN "renard" P.masculine ;
  dog_N = P.mkN "chien" P.masculine ;
  cat_N = P.mkN "chat" P.masculine ;
  car_N = P.mkN "voiture" P.feminine ;
  house_N = P.mkN "maison" P.feminine ;
  book_N = P.mkN "livre" P.masculine ;
  apple_N = P.mkN "pomme" P.feminine ;
  red_A = L.red_A ;
  cold_A = L.cold_A ;
  once_Adv = P.mkAdv "autrefois" ;
  rooster_N = P.mkN "coq" P.masculine ;
  hen_N = P.mkN "poule" P.feminine ;
  go_V = I.aller_V ;
  sauna_N = P.mkN "sauna" P.masculine ;
  there_Adv = P.mkAdv "là" ;
  be_V = I.être_V ;
  water_N = P.mkN "eau" "eaux" P.feminine ;
  and_Conj = rglAndConj ;
  but_Conj = lin Conj {s1 = [] ; s2 = "mais" ; n = X.Sg} ;
  command_V2V = P.mkV2V (P.mkV "ordonner") P.dative P.genitive ;
  fetch_V2 = P.mkV2 (P.mkV "chercher") ;
  self_Adv = P.mkAdv "lui-même" ;
  hit_V2 = P.mkV2 (P.mkV "verser") ;
  steam_N = P.mkN "vapeur" P.feminine ;
  rise_V = P.etreV (P.mkV "monter") ;
  bench_N = P.mkN "banc" P.masculine ;
  toPerson_Prep = P.dative ;
  well_N = P.mkN "puits" "puits" P.masculine ;
  say_V = P.mkV I.dire_V2 ;
  good_A = P.prefixA (P.mkA "bon" "bonne") ;
  dear_A = P.prefixA (P.mkA "cher" "chère") ;
  beautiful_A = P.prefixA (P.mkA "beau" "bel" "belle" "beaux" "bellement") ;
  i_Pron = {rgl = mkNP SyntaxFre.i_Pron} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = P.mkV2 (P.mkV "donner") ;
  give_V3 = P.mkV3 (P.mkV "donner") ;
  bring_V2 = P.mkV2 (P.mkV "apporter") ;
  bring_V3 = P.mkV3 (P.mkV "apporter") ;
  cup_N = P.mkN "tasse" P.feminine ;
  bog_N = P.mkN "marais" "marais" P.masculine ;
  iron_N = P.mkN "fer" P.masculine ;
  smith_N = P.mkN "forgeron" P.masculine ;
  awl_N = P.mkN "alêne" P.feminine ;
  cobbler_N = P.mkN "cordonnier" P.masculine ;
  shoe_N = P.mkN "chaussure" P.feminine ;
  hostess_N = P.mkN "hôtesse" P.feminine ;
  take_V3 = P.mkV3 (P.mkV "apporter") ;
  meanwhile_Adv = P.mkAdv "pendant ce temps" ;
  die_V = I.mourir_V ;
  know_VS = P.mkVS (P.mkV I.savoir_V2) ;
  this_Pron = {rgl = mkNP this_Quant} ;
  if_Subj = SyntaxFre.if_Subj ;

  oldMan_N = P.mkN "vieil homme" "vieux hommes" P.masculine ;
  mitten_N = P.mkN "moufle" P.feminine ;
  tinyMouse_N = P.mkN "petite souris" "petites souris" P.feminine ;
  mouse_N = P.mkN "souris" "souris" P.feminine ;
  tinyMouseName_N = P.mkN "Petite Souris" "Petites Souris" P.feminine ;
  littleFrog_N = P.mkN "petite grenouille" P.feminine ;
  littleFrogName_N = P.mkN "Petite Grenouille" P.feminine ;
  quickHare_N = P.mkN "lièvre rapide" P.masculine ;
  quickHareName_N = P.mkN "Lièvre Rapide" P.masculine ;
  sisterFoxName_N = P.mkN "Sœur Renarde" P.feminine ;
  wolf_N = P.mkN "loup" P.masculine ;
  brotherWolfName_N = P.mkN "Frère Loup" P.masculine ;
  bear_N = P.mkN "ours" "ours" P.masculine ;
  bigBearName_N = P.mkN "Grand Ours" "Grands Ours" P.masculine ;
  boar_N = P.mkN "sanglier" P.masculine ;
  proudBoarName_N = P.mkN "Sanglier Fier" P.masculine ;
  hunter_N = P.mkN "chasseur" P.masculine ;
  animal_N = P.mkN "animal" "animaux" P.masculine ;
  pelt_N = P.mkN "peau" "peaux" P.feminine ;
  oneDay_Adv = P.mkAdv "un jour" ;
  then_Adv = P.mkAdv "puis" ;
  so_Adv = P.mkAdv "alors" ;
  now_Adv = P.mkAdv "maintenant" ;
  togetherInside_Adv = P.mkAdv "ensemble à l’intérieur" ;
  suddenly_Adv = P.mkAdv "soudain" ;
  everywhere_Adv = P.mkAdv "partout" ;
  comeBy_V = P.etreV (P.mkV (P.mkV "passer") "par là") ;
  hopBy_V = P.etreV (P.mkV (P.mkV "arriver") "en sautillant") ;
  runBy_V = P.etreV (P.mkV (P.mkV "arriver") "en courant") ;
  walkBy_V = P.etreV (P.mkV (P.mkV "arriver") "à pied") ;
  sitDown_V = P.reflV (P.mkV I.asseoir_V2) ;
  sit_V = P.reflV (P.mkV "installer") ;
  lose_V2 = P.mkV2 (P.mkV I.perdre_V2) ;
  climbInto_V2 = P.mkV2 (P.etreV (P.mkV "entrer")) (P.mkPrep "dans") ;
  see_V2 = P.mkV2 (P.mkV I.voir_V2) ;
  fireAt_V2 = P.mkV2 (P.mkV "tirer") (P.mkPrep "sur") ;
  he_Pron = {rgl = mkNP SyntaxFre.he_Pron} ;
  InanimatePronNP noun = mkNP (case noun.g of {
    C.Masc => SyntaxFre.he_Pron ; C.Fem => SyntaxFre.she_Pron
    }) ;

  BareNP noun = mkNP (P.mkPN (noun.s ! X.Sg) noun.g) ;
  ThisNP noun = mkNP this_Quant noun ;
  BaseNPList first second = mkListNP first second ;
  ConsNPList first rest = mkListNP first rest ;
  ConjNPList conjunction values = mkNP conjunction values ;
  PresentPredNP_S subject complement = mkS presentTense positivePol (mkCl subject complement) ;
  InitialPastExistentialS adverb nounPhrase = lin S {
    s = table {m => adverb.s ++ SOFT_BIND ++ "," ++ (mkS pastTense positivePol (mkCl nounPhrase)).s ! m}
    } ;
  InitialPastExistentialAdvS initial nounPhrase trailing = lin S {
    s = table {m => initial.s ++ SOFT_BIND ++ "," ++ (mkS pastTense positivePol (mkCl nounPhrase)).s ! m ++ trailing.s}
    } ;
  SeeMittenMoving_S subject = mkS presentTense anteriorAnt positivePol
    (mkCl subject (mkVP (P.mkV2V (P.mkV I.voir_V2) P.accusative P.accusative)
      (mkNP the_Det mitten_N) (mkVP (P.mkV "bouger")))) ;
  WhoIn_Utt container = lin Utt {
    s = CAPIT ++ (mkUtt (mkQS presentTense positivePol (mkQCl who_IP (SyntaxFre.mkAdv in_Prep container)))).s ++ SOFT_BIND ++ "?"
    } ;
  WhoAreYou_Utt = lin Utt {s = "Qui es-tu" ++ SOFT_BIND ++ "?"} ;
  CanIComeInToo_Utt = lin Utt {s = "Est-ce que je peux entrer aussi" ++ SOFT_BIND ++ "?"} ;
  YesComeIn_Utt = lin Utt {s = "Oui" ++ SOFT_BIND ++ "." ++ "Entre" ++ SOFT_BIND ++ "."} ;
  NP_Utt nounPhrase = lin Utt {s = CAPIT ++ (mkUtt nounPhrase).s ++ SOFT_BIND ++ "."} ;
  Concat_Utt first second = lin Utt {s = first.s ++ second.s} ;
  Grunt_Utt = lin Utt {s = "Grouik" ++ SOFT_BIND ++ "," ++ "grouik" ++ SOFT_BIND ++ "," ++ "grouik" ++ SOFT_BIND ++ "!"} ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP aPl_Det noun ;
  DefPluralNP noun = mkNP thePl_Det noun ;
  PrepNP_Adv prep nounPhrase = SyntaxFre.mkAdv prep nounPhrase ;
  ComplV2_VP verb _ object = mkVP verb object ;
  ClimbInto_VP object = mkVP climbInto_V2 object ;
  ComplV3_VP verb _ object recipient = mkVP verb recipient object ;
  ComplTakeV3_VP verb _ object destination = mkVP verb destination object ;
  ComplV2V_VP verb addressee embedded _ object = mkVP verb addressee (mkVP embedded object) ;
  TransferToAddressee_VP verb = mkVP verb (mkNP youSg_Pron) (mkNP (P.mkPN "ça")) ;
  VerbInitialPastS subject verbPhrase = mkS presentTense anteriorAnt positivePol (mkCl subject verbPhrase) ;
  AnaphoricPastS subject verbPhrase = mkS presentTense anteriorAnt positivePol (mkCl subject verbPhrase) ;
  AnaphoricAdvPastS subject adverb verbPhrase =
    mkS presentTense anteriorAnt positivePol (mkCl subject (mkVP verbPhrase adverb)) ;
  PresentProDropS person verbPhrase = mkS presentTense positivePol (mkCl person.subject verbPhrase) ;
  ConditionalS condition conjunction consequence = lin S {
    s = table {m => condition.s ! m ++ SOFT_BIND ++ "," ++ conjunction.s ++ consequence.s ! m}
    } ;
  CoordS conjunction left right = mkS conjunction (mkListS left right) ;
  CommaS left right = lin S {s = table {m => left.s ! m ++ SOFT_BIND ++ "," ++ right.s ! m}} ;
  SemicolonS left right = lin S {s = table {m => left.s ! m ++ SOFT_BIND ++ ";" ++ right.s ! m}} ;
  Exclamation_Utt sentence = lin Utt {s = CAPIT ++ sentence.s ! C.Indic ++ SOFT_BIND ++ "!"} ;
  Colon_Utt sentence = lin Utt {s = CAPIT ++ sentence.s ! C.Indic ++ SOFT_BIND ++ ":"} ;
  AddressImp_Utt adjective1 noun1 adjective2 noun2 verbPhrase = lin Utt {
    s =
      CAPIT ++ (mkCN adjective1 noun1).s ! X.Sg ++ SOFT_BIND ++ "," ++
      (mkCN adjective2 noun2).s ! X.Sg ++ SOFT_BIND ++ "," ++
      (mkUtt (mkImp verbPhrase)).s ++ SOFT_BIND ++ "!"
    } ;
  AddressImpPeriod_Utt adjective1 noun1 adjective2 noun2 verbPhrase = lin Utt {
    s =
      CAPIT ++ (mkCN adjective1 noun1).s ! X.Sg ++ SOFT_BIND ++ "," ++
      (mkCN adjective2 noun2).s ! X.Sg ++ SOFT_BIND ++ "," ++
      (mkUtt (mkImp verbPhrase)).s ++ SOFT_BIND ++ "."
    } ;
  KnowingPossessionPastS subject action possessor possessed = let
    possession : SyntaxFre.S = mkS pastTense positivePol (mkCl possessor (mkVP (P.mkV2 I.avoir_V) possessed)) ;
    reason : SyntaxFre.Adv = SyntaxFre.mkAdv because_Subj (mkS pastTense positivePol (mkCl subject (mkVP know_VS possession)))
    in lin S {s = table {m => (mkS presentTense anteriorAnt positivePol (mkCl subject action)).s ! m ++ SOFT_BIND ++ "," ++ reason.s}} ;
  PastPerfectResultS subject _ temporal location resultVerb =
    mkS pastTense anteriorAnt positivePol
      (mkCl subject (mkVP (mkVP (mkVP resultVerb) temporal) location)) ;
  But_Utt conjunction sentence = lin Utt {
    s = CAPIT ++ conjunction.s2 ++ sentence.s ! C.Indic ++ SOFT_BIND ++ "."
    } ;

  Partitive_Object = {marker = False} ;
  Total_Object = {marker = True} ;
  FirstSingular_Person = {subject = mkNP i_Pron} ;
  SecondSingular_Person = {subject = mkNP youSg_Pron} ;
  ThirdSingular_Person = {subject = mkNP he_Pron} ;
  ExternalDestination_Rel = P.dative ;
  ExternalStaticLocation_Rel = P.mkPrep "près de" ;
  ExternalSource_Rel = from_Prep ;

linref
  Pron = \pronoun -> (mkUtt pronoun.rgl).s ;
  V2 = \verb -> verb.s ! C.VInfin False ;
  V3 = \verb -> verb.s ! C.VInfin False ;
  V2V = \verb -> verb.s ! C.VInfin False ;
  VS = \verb -> verb.s ! C.VInfin False ;
  Prep = \prep -> prep.s ++ R.prepCase prep.c ;
  Subj = \subj -> subj.s ;
}
