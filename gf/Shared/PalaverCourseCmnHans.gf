concrete PalaverCourseCmnHans of PalaverCourse = open
  SyntaxChi,
  (P = ParadigmsChi),
  (R = ResChi),
  Prelude
in {
flags coding=utf8 ;
flags lexer=text ; unlexer=concat ;

param V3Frame = RecipientObject | Benefactive | Transfer ;

oper
  rglAndConj : SyntaxChi.Conj = and_Conj ;
  sentence : Str -> SyntaxChi.S = \text -> lin S {preJiu = text ; postJiu = []} ;
  punctuate : Str -> Str -> SyntaxChi.Utt = \text, mark -> lin Utt {s = text ++ mark} ;
  baVP : SyntaxChi.V -> SyntaxChi.NP -> SyntaxChi.NP -> SyntaxChi.VP = \v,object,goal ->
    R.insertAdv (ss (R.ba_s ++ R.linNP object)) (mkVP (P.mkV2 v) goal) ;

lincat
  N = SyntaxChi.N ;
  A = SyntaxChi.A ;
  S = SyntaxChi.S ;
  NP = SyntaxChi.NP ;
  VP = SyntaxChi.VP ;
  V = SyntaxChi.V ;
  Adv = SyntaxChi.Adv ;
  Conj = SyntaxChi.Conj ;
  SpatialRelation = SyntaxChi.Prep ;
  Utt = SyntaxChi.Utt ;
  BasicPhrase = {s : Str} ;
  V2 = SyntaxChi.V2 ;
  V3 = {rgl : SyntaxChi.V ; frame : V3Frame} ;
  V2V = SyntaxChi.V2V ;
  VS = SyntaxChi.VS ;
  Pron = {rgl : SyntaxChi.NP} ;
  Prep = SyntaxChi.Prep ;
  Subj = SyntaxChi.Subj ;
  ObjectCase = {marker : Bool} ;
  SubjectPerson = {subject : SyntaxChi.NP} ;

lin
  IndefN_Utt noun = mkUtt (mkNP a_Det noun) ;
  DefN_Utt noun = mkUtt (mkNP noun) ;
  PredA_Utt noun adjective = mkUtt (mkS (mkCl (mkNP noun) adjective)) ;
  Sentence_Utt value = punctuate (R.linS value) "。" ;
  IndefNP noun = mkNP a_Det noun ;
  DefNP noun = mkNP noun ;
  CoordNP conjunction left right = mkNP conjunction left right ;
  UseV_VP verb = mkVP verb ;
  AdvVP verbPhrase adverb = mkVP verbPhrase adverb ;
  PastPosS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  InitialAdvS adverb value = sentence (adverb.s ++ "，" ++ R.linS value) ;
  NegPastExistentialS adverb _ noun = sentence (adverb.s ++ "没有" ++ noun.s) ;
  Destination_Rel = P.mkPrep "到" [] P.zai_placeAdvType ;
  StaticLocation_Rel = P.mkPrep "在" [] P.zai_placeAdvType ;
  Source_Rel = P.mkPrep "从" [] P.zai_placeAdvType ;
  SpatialNP_Adv relation nounPhrase = SyntaxChi.mkAdv relation nounPhrase ;
  Greeting_Phrase = {s = "你好"} ;
  Leaving_Phrase = {s = "再见"} ;
  Gratitude_Phrase = {s = "谢谢"} ;
  ThanksResponse_Phrase = {s = "不客气"} ;
  PoliteAttention_Phrase = {s = "请问"} ;
  Apology_Phrase = {s = "对不起"} ;
  Agreement_Phrase = {s = "对"} ;
  Disagreement_Phrase = {s = "不对"} ;
  BasicPhrase_Utt phrase = lin Utt {s = phrase.s} ;

  fox_N = P.mkN "狐狸" "只" ;
  dog_N = P.mkN "狗" "只" ;
  cat_N = P.mkN "猫" "只" ;
  car_N = P.mkN "汽车" "辆" ;
  house_N = P.mkN "房子" "间" ;
  book_N = P.mkN "书" "本" ;
  apple_N = P.mkN "苹果" "个" ;
  red_A = P.colourA "红" ;
  cold_A = P.mkA "冷" ;
  once_Adv = P.mkAdv "从前" P.timeAdvType ;
  rooster_N = P.mkN "公鸡" "只" ;
  hen_N = P.mkN "母鸡" "只" ;
  go_V = P.mkV "去" ;
  sauna_N = P.mkN "桑拿房" "间" ;
  there_Adv = P.mkAdv "那里" P.placeAdvType ;
  be_V = P.mkV "有" ;
  water_N = P.mkN "水" ;
  and_Conj = rglAndConj ;
  but_Conj = P.mkConj "可是" ;
  command_V2V = P.mkV2V "命令" ;
  fetch_V2 = P.mkV2 "取来" ;
  self_Adv = P.mkAdv "亲自" P.mannerAdvType ;
  hit_V2 = P.mkV2 "制造" ;
  steam_N = P.mkN "蒸汽" ;
  rise_V = P.mkV "坐下" ;
  bench_N = P.mkN "长凳" "张" ;
  toPerson_Prep = P.mkPrep "到" [] P.zai_placeAdvType ;
  well_N = P.mkN "井" "口" ;
  say_V = P.mkV "说" ;
  good_A = P.mkA "善良" ;
  dear_A = P.mkA "亲爱" ;
  beautiful_A = P.mkA "漂亮" ;
  i_Pron = {rgl = mkNP SyntaxChi.i_Pron} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = pronoun.rgl ;
  give_V2 = P.mkV2 "给" ;
  give_V3 = {rgl = P.mkV "给" ; frame = RecipientObject} ;
  bring_V2 = P.mkV2 "带来" ;
  bring_V3 = {rgl = P.mkV "带来" ; frame = Benefactive} ;
  cup_N = P.mkN "杯子" "个" ;
  bog_N = P.mkN "沼泽" "片" ;
  iron_N = P.mkN "铁" ;
  smith_N = P.mkN "铁匠" "位" ;
  awl_N = P.mkN "锥子" "把" ;
  cobbler_N = P.mkN "鞋匠" "位" ;
  shoe_N = P.mkN "鞋" "双" ;
  hostess_N = P.mkN "女主人" "位" ;
  take_V3 = {rgl = P.mkV "送给" ; frame = Transfer} ;
  meanwhile_Adv = P.mkAdv "与此同时" P.timeAdvType ;
  die_V = P.mkV "死" ;
  know_VS = P.mkVS "知道" ;
  this_Pron = {rgl = P.mkpNP "这"} ;
  if_Subj = SyntaxChi.if_Subj ;

  MassNP noun = mkNP noun ;
  IndefPluralNP noun = mkNP somePl_Det noun ;
  DefPluralNP noun = mkNP noun ;
  PrepNP_Adv prep nounPhrase = SyntaxChi.mkAdv prep nounPhrase ;
  ComplV2_VP verb _ object = mkVP verb object ;
  ComplV3_VP verb _ object recipient = case verb.frame of {
    RecipientObject => R.insertObj recipient (mkVP (P.mkV2 verb.rgl) object) ;
    Benefactive => R.insertAdv (ss ("给" ++ R.linNP recipient)) (mkVP (P.mkV2 verb.rgl) object) ;
    Transfer => baVP verb.rgl object recipient
    } ;
  ComplTakeV3_VP verb _ object destination = baVP verb.rgl object destination ;
  ComplV2V_VP verb addressee embedded _ object = mkVP verb addressee (mkVP embedded object) ;
  TransferToAddressee_VP verb = let you = mkNP SyntaxChi.youSg_Pron in case verb.frame of {
    Benefactive => R.insertAdv (ss ("给" ++ R.linNP you)) (mkVP verb.rgl) ;
    RecipientObject | Transfer => mkVP (P.mkV2 verb.rgl) you
    } ;
  VerbInitialPastS subject verbPhrase = mkS pastTense positivePol (mkCl subject verbPhrase) ;
  AnaphoricPastS _ verbPhrase = mkS pastTense positivePol (mkCl (P.mkpNP "") verbPhrase) ;
  AnaphoricAdvPastS _ adverb verbPhrase =
    mkS pastTense positivePol (mkCl (P.mkpNP "")
      (verbPhrase ** {prePart = adverb.s ++ verbPhrase.prePart})) ;
  PresentProDropS person verbPhrase = mkS presentTense positivePol (mkCl person.subject verbPhrase) ;
  ConditionalS condition conjunction consequence = sentence
    (conjunction.prePart ++ R.linS consequence ++ "，" ++ R.linS condition ++ conjunction.sufPart) ;
  CoordS _ left right = sentence (R.linS left ++ "，" ++ R.linS right) ;
  CommaS left right = sentence (R.linS left ++ "，" ++ R.linS right) ;
  SemicolonS left right = sentence (R.linS left ++ "；" ++ R.linS right) ;
  Exclamation_Utt value = punctuate (R.linS value) "！" ;
  Colon_Utt value = punctuate (R.linS value) "：" ;
  AddressImp_Utt adjective1 noun1 adjective2 noun2 verbPhrase = punctuate
    ((mkUtt (mkNP (mkCN adjective1 noun1))).s ++ "，" ++
     (mkUtt (mkNP (mkCN adjective2 noun2))).s ++ "，" ++
     (mkUtt (mkImp verbPhrase)).s) "！" ;
  AddressImpPeriod_Utt adjective1 noun1 adjective2 noun2 verbPhrase = punctuate
    ((mkUtt (mkNP (mkCN adjective1 noun1))).s ++ "，" ++
     (mkUtt (mkNP (mkCN adjective2 noun2))).s ++ "，" ++
     (mkUtt (mkImp verbPhrase)).s) "。" ;
  KnowingPossessionPastS subject action possessor possessed = sentence
    ("因为" ++ know_VS.s ++ R.linNP possessor ++ be_V.s ++ R.linNP possessed ++ "，" ++
     R.linS (AnaphoricPastS subject action)) ;
  PastPerfectResultS subject _ temporal location resultVerb = sentence
    (temporal.s ++ "，" ++ R.linNP subject ++ "已经" ++ location.s ++ R.infVP (mkVP resultVerb) ++ "了") ;
  But_Utt _ value = punctuate ("可是，" ++ R.linS value) "。" ;

  Partitive_Object = {marker = False} ;
  Total_Object = {marker = True} ;
  FirstSingular_Person = {subject = mkNP SyntaxChi.i_Pron} ;
  SecondSingular_Person = {subject = mkNP SyntaxChi.youSg_Pron} ;
  ThirdSingular_Person = {subject = mkNP SyntaxChi.he_Pron} ;
  ExternalDestination_Rel = P.mkPrep "在" "上" P.zai_placeAdvType ;
  ExternalStaticLocation_Rel = P.mkPrep "在" [] P.zai_placeAdvType ;
  ExternalSource_Rel = P.mkPrep "从" [] P.zai_placeAdvType ;

linref
  N = \noun -> noun.s ;
  A = \adjective -> adjective.s ! R.Attr ;
  V = \verb -> verb.s ;
  Adv = \adverb -> adverb.s ;
  Conj = \conjunction -> (conjunction.s ! R.CSent).s2 ;
  Pron = \pronoun -> R.linNP pronoun.rgl ;
  V2 = \verb -> verb.s ;
  V3 = \verb -> verb.rgl.s ;
  V2V = \verb -> verb.s ;
  VS = \verb -> verb.s ;
  Prep = \prep -> prep.prepPre ++ prep.prepPost ;
  Subj = \subj -> subj.prePart ++ subj.sufPart ;
}
