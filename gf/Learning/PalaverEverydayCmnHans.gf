concrete PalaverEverydayCmnHans of PalaverEveryday =
  open SyntaxChi, Prelude, (P = ParadigmsChi), (L = LexiconChi), (G = GrammarChi), (E = ExtendChi), (C = ConstructionChi) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = {amount, vessel : NP} ; Message = {s : Str} ;
  Preference = Utt ; PersonalName = NP ; Repair = VP ;
  Country, City = NP ;
  SpokenLanguage = NP ;
  Role = {model, answers : CN} ;
  Activity = VP ;
lincat Place, Transport = NP ; Location = Adv ;
lincat Quantity = {model, answers : Card} ; ShopItem = CN ;
lincat EuroAmount = {model, answers : Card} ;
lincat Pointing = {model, answers : NP} ;
lincat ClockTime = {model, answers : Card ; label : Str} ;
lincat Weekday = Adv ** {label : Str} ;
lin
  DrinkLabel drink = mkUtt (mkNP drink) ;
  CountryLabel country = mkUtt country ;
  CityLabel city = mkUtt city ;
  LanguageLabel language = mkUtt language ;
  RoleLabel role = mkUtt (mkNP role.answers) ;
  ActivityLabel activity = mkUtt activity ;
  TransportLabel mode = mkUtt mode ;
  RoomModel count = roomRequest count.model ;
  RoomAnswers count = roomRequest count.answers ;
  HelpModel = helpQuestion youSg_Pron i_Pron ;
  HelpAnswers = variants {helpQuestion youSg_Pron i_Pron ; helpQuestion youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion i_Pron youSg_Pron ; helpQuestion i_Pron youPol_Pron} ;
  Monday = weekday (C.weekdayN C.monday_Weekday) (C.weekdayPunctualAdv C.monday_Weekday) ;
  Tuesday = weekday (C.weekdayN C.tuesday_Weekday) (C.weekdayPunctualAdv C.tuesday_Weekday) ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv P.emptyPrep (mkIP which_IDet (P.mkN "天" ""))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv P.emptyPrep (mkIP (lin IDet (how8many_IDet ** {s = "几"})) hour_N)) ;
  MeetingPlaceQuestion = meetingQuestion (mkIAdv (P.mkPrep "在") (lin IP where_IAdv)) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meetingAnswers <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meetingAnswers (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv (P.mkPrep "在") place) ;
  MeetingPlaceAnswers place = meetingAnswers (mkAdv (P.mkPrep "在") place) ;
  MeetingPlaceNegative place = meeting negativePol (mkAdv (P.mkPrep "在") place) ;
  MeetingPlaceShort place = mkUtt (mkAdv (P.mkPrep "在") place) ;
  MorningNine = clockTime "9" "9" "09:00" ;
  AfternoonThree = clockTime "3" "15" "15:00" ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = clockQuestion ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (clockNumber time.model) ;
  ClockAnswers time = clockReply (clockNumber time.answers) ;
  ClockShort time = variants {mkUtt (clockNumber time.answers) ; {s = time.label}} ;
  CloseBy = {model = barePointing this_Quant ; answers = variants {barePointing this_Quant ; this_NP}} ;
  OverThere = {model = barePointing that_Quant ; answers = variants {barePointing that_Quant ; that_NP}} ;
  IdentificationModel pointing item = identify positivePol pointing.model item ;
  IdentificationAnswers pointing item = variants {
    identify positivePol pointing.answers item ; mkUtt (mkS (mkCl pointing.answers item)) ;
    identify positivePol (mkNP (E.ProDrop it_Pron)) item ; mkUtt (mkS (mkCl (mkVP item)))} ;
  IdentificationNegative pointing item = variants {
    identify negativePol pointing.answers item ; mkUtt (mkS negativePol (mkCl pointing.answers item)) ;
    identify negativePol (mkNP (E.ProDrop it_Pron)) item ; mkUtt (mkS negativePol (mkCl (mkVP item)))} ;
  IdentificationShort item = variants {mkUtt (mkNP a_Det item) ; mkUtt item} ;
  ItemName item = mkUtt (mkNP a_Det item) ;
  OneEuro = quantity "1" ;
  TwoEuros = quantity "2" ;
  FiveEuros = quantity "5" ;
  TenEuros = quantity "10" ;
  PriceQuestion count item = priceQuestion (mkNP count.model item) ;
  PriceQuestionAnswers count item = priceQuestion (mkNP count.answers item) ;
  PriceModel count item amount = priceReply (mkNP count.model item) (mkNP amount.model euro_N) ;
  PriceAnswers count item amount = priceReply (mkNP count.answers item) (mkNP amount.answers euro_N) ;
  PriceShort amount = mkUtt (mkNP amount.answers euro_N) ;
  One = quantity "1" ;
  Two = quantity "2" ;
  Three = quantity "3" ;
  Apple = mkCN L.apple_N ;
  TravelTicket = mkCN (P.mkN "车票" "张") ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; mkUtt np} ;
  DestinationModel place = destination i_Pron positivePol place ;
  DestinationAnswers place = variants {destination i_Pron positivePol place ; destination (E.ProDrop i_Pron) positivePol place} ;
  DestinationNegative place = destination i_Pron negativePol place ;
  DestinationShort place = mkUtt place ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 "在") place)) ;
  Bus = mkNP (P.mkN "公共汽车" "辆") ;
  Train = mkNP L.train_N ;
  TransportQuestion = transportQuestion youSg_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youSg_Pron ; transportQuestion youPol_Pron} ;
  TransportModel mode = transport i_Pron positivePol mode ;
  TransportAnswers mode = variants {transport i_Pron positivePol mode ; transport (E.ProDrop i_Pron) positivePol mode} ;
  TransportNegative mode = transport i_Pron negativePol mode ;
  TransportShort mode = mkUtt mode ;
  Station = mkNP (P.mkN "火车站") ;
  Hotel = mkNP (P.mkN "旅馆") ;
  Toilet = mkNP (P.mkN "厕所") ;
  Near place = mkAdv (P.mkPrep "" "附近" P.placeAdvType) place ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place)) ;
  LocationModel place location = mkUtt (mkS (mkCl place location)) ;
  LocationAnswers place location = variants {mkUtt (mkS (mkCl place location)) ; mkUtt (mkS (mkCl (mkVP location)))} ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "茶") ;
  Coffee = mkCN (P.mkN "咖啡") ;
  Glass drink = portion (P.mkN "玻璃杯") drink ;
  Cup drink = portion (P.mkN "茶杯") drink ;
  ServingName serving = specifyVessel (mkPhr (mkUtt serving.amount)) serving.vessel ;
  Request serving = specifyVessel
    (mkPhr (mkUtt (mkImp (giveTo (mkNP i_Pron) serving.amount))) please_Voc) serving.vessel ;
  BriefRequest serving = specifyVessel (mkPhr (mkUtt serving.amount)) serving.vessel ;
  AvailabilityQuestion drink = mkUtt (mkQS (availabilityCl drink)) ;
  AvailableReply drink = mkUtt (mkS (availabilityCl drink)) ;
  UnavailableReply drink = mkUtt (mkS negativePol (availabilityCl drink)) ;
  AvailableShort = {s = "有"} ;
  UnavailableShort = {s = "没" ++ "有"} ;
  Like drink = preference positivePol drink ;
  DoNotLike drink = preference negativePol drink ;
  PreferenceModel p = p ;
  PreferenceAnswers p = p ;
  RequestBill = mkPhr (mkUtt (mkImp (mkVP (P.mkV "结账")))) please_Voc ;
  BriefBill = mkUtt (mkImp (mkVP (P.mkV "结账"))) ;
  Lina = mkNP (P.mkPN "莉娜") ;
  Omar = mkNP (P.mkPN "奥马尔") ;
  NameQuestion = nameQuestion youSg_Pron ;
  NameQuestionAnswers = variants {nameQuestion youSg_Pron ; nameQuestion youPol_Pron} ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = repeatSpeech ;
  SlowerSpeech = mkVP (mkVP (P.mkV "说")) (P.mkAdv "慢一点" P.mannerAdvType) ;
  RepairModel action = repair action ;
  RepairAnswers action = variants {repair action ; mkUtt (mkImp action)} ;
  FinnishLanguage = C.languageNP C.finnish_Language ;
  GermanLanguage = C.languageNP C.german_Language ;
  EnglishLanguage = C.languageNP C.english_Language ;
  LanguagesQuestion = languagesQuestion youSg_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youSg_Pron ; languagesQuestion youPol_Pron} ;
  LanguageModel language = languageReply i_Pron positivePol language ;
  LanguageAnswers language = variants {languageReply i_Pron positivePol language ; languageReply (E.ProDrop i_Pron) positivePol language} ;
  LanguageShort language = mkUtt language ;
  LanguageNegative language = languageReply i_Pron negativePol language ;
  Student = {model = mkCN (P.mkN "大学生" "名") ; answers = mkCN (P.mkN "大学生" "名")} ;
  Teacher = {model = mkCN L.teacher_N ; answers = mkCN L.teacher_N} ;
  RoleQuestion = roleQuestion youSg_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youSg_Pron ; roleQuestion youPol_Pron} ;
  RoleModel role = roleReply i_Pron positivePol role.model ;
  RoleAnswers role = variants {roleReply i_Pron positivePol role.answers ; roleReply (E.ProDrop i_Pron) positivePol role.answers} ;
  RoleShort role = mkUtt (mkNP role.answers) ;
  RoleNegative role = roleReply i_Pron negativePol role.answers ;
  Reading = mkVP (P.mkV "阅读") ;
  Walking = mkVP (P.mkV "散步") ;
  InterestQuestion = interestQuestion youSg_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youSg_Pron ; interestQuestion youPol_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = variants {interestReply i_Pron positivePol activity ; interestReply (E.ProDrop i_Pron) positivePol activity} ;
  InterestShort activity = mkUtt activity ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN "芬兰") ;
  Germany = mkNP (P.mkPN "德国") ;
  Helsinki = mkNP (P.mkPN "赫尔辛基") ;
  Berlin = mkNP (P.mkPN "柏林") ;
  OriginQuestion = originQuestion youSg_Pron ;
  OriginQuestionAnswers = variants {originQuestion youSg_Pron ; originQuestion youPol_Pron} ;
  ResidenceQuestion = residenceQuestion youSg_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youSg_Pron ; residenceQuestion youPol_Pron} ;
  OriginModel country = originReply i_Pron country ;
  OriginAnswers country = variants {originReply i_Pron country ; originReply (E.ProDrop i_Pron) country} ;
  ResidenceModel city = residenceReply i_Pron (P.mkPrep "在") city ;
  ResidenceAnswers city = variants {residenceReply i_Pron (P.mkPrep "在") city ; residenceReply (E.ProDrop i_Pron) (P.mkPrep "在") city} ;
  OriginShort country = mkUtt country ;
  ResidenceShort city = variants {mkUtt city ; mkUtt (mkAdv (P.mkPrep "在") city)} ;
  CountryResidence country = residenceReply i_Pron (P.mkPrep "在") country ;
  CityOrigin city = originReply i_Pron city ;
oper
  -- One room is requested; the second clause gives the stay duration.
  roomRequest : Card -> Utt = \n -> mkUtt (mkS (P.mkConj "，")
    (mkS (mkCl (mkNP i_Pron) want_VV (mkVP (P.mkV2 "要") (mkNP (mkCard "1") (P.mkN "房间" "间")))))
    (mkS (mkCl (mkNP (E.ProDrop i_Pron)) (P.mkV2 "住") (mkNP n (P.mkN "晚" ""))))) ;
  help_V2 : V2 = P.mkV2 "帮" ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP helper) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = we_Pron ;
  meetingVP : VP = mkVP (P.mkV "见面") ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.mkPrep "" "" P.timeAdvType) (clockNumber n) ;
  meetingAnswers : Adv -> Utt = \detail -> variants {meeting positivePol detail ;
    mkUtt (mkS (mkCl (mkNP (E.ProDrop we_Pron)) (mkVP meetingVP detail)))} ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (mkIComp (mkIP (lin IDet (how8many_IDet ** {s = "几"})) hour_N)) clockSubject)) ;
  clockNumber : Card -> NP = \n -> mkNP n hour_N ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl clockSubject np)) ;
  hour_N : N = P.mkN "点" "" ;
  clockSubject : NP = mkNP (P.mkN "现在" "") ;
  barePointing : Quant -> NP = \q -> lin NP {s = q.s ; det = []} ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Price questions use the object slot of 要, with 多少 as the money determiner.
  cost_V : V = (P.mkV "要") ;
  euro_N : N = (P.mkN "欧元" "") ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl (mkIP (lin IDet (how8many_IDet ** {s = how8much_IAdv.s})) (P.mkN "钱" "")) items (P.mkV2 cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Card} = \n ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n)}} ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (mkUtt (mkImp (giveTo (mkNP i_Pron) np))) please_Voc ;
  destination : Pron -> Pol -> NP -> Utt = \speaker,pol,place ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (P.mkVV "想") (mkVP (P.mkV2 "去") place))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (lin IAdv {s = (P.mkAdv "怎么").s}) (mkCl (mkNP speaker) L.go_V))) ;
  transport : Pron -> Pol -> NP -> Utt = \speaker,pol,mode ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (P.mkV2 "坐") mode)) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (speaker)) (L.do_V2))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkNP role))) ;
  interestQuestion : Pron -> Utt = \speaker ->
    interestReply speaker positivePol (mkVP L.do_V2 (inSituObject whatSg_IP)) ;
  interestReply : Pron -> Pol -> VP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (P.mkVV "喜欢") activity))) ;
  -- Mandarin wh-questions keep the question word in object position
  -- (你会说哪些语言). The RGL slash question fronts it, so these questions
  -- reuse the declarative reply with the interrogative as its object.
  inSituObject : IP -> NP = \object -> lin NP {s = object.s ; det = []} ;
  languagesQuestion : Pron -> Utt = \speaker ->
    languageReply speaker positivePol (inSituObject (mkIP which_IQuant pluralNum (mkCN L.language_N))) ;
  languageReply : Pron -> Pol -> NP -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (P.mkVV "会") (mkVP L.speak_V2 language)))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IDet (P.mkN "国家" "个")) (mkNP speaker) (P.mkV2 "来自"))) ;
  -- Keep the governed location after the verb (住在城市).
  postV2 : V -> Prep -> V2 = \verb,prep ->
    let transitive : V2 = P.mkV2 verb prep in transitive ** {hasPrep = False} ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet (P.mkN "城市" "个")) (mkNP speaker) (postV2 (P.mkV "住") (P.mkPrep "在")))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 "来自") place)) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (postV2 (P.mkV "住") prep) place)) ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 "叫") name)) ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP speaker) (P.mkV2 "叫"))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt (mkImp action)) please_Voc ;
  -- A frequency complement follows 说 without the manner marker 得 that
  -- generic AdvVP inserts. Preserve the real VP and its preverbal 再.
  repeatSpeech : VP = let speech : VP = mkVP (P.mkAdV "再") (mkVP (P.mkV "说"))
    in speech ** {compl = speech.compl ++ "一" ++ "遍"} ;
  preference : Pol -> CN -> Utt = \pol,drink ->
    mkUtt (mkS pol (mkCl (mkNP i_Pron) L.like_V2 (mkNP drink))) ;
  -- ExistNP uses regular negation (不). Structural have_V2 carries 有's 没
  -- negation; an impersonal clause supplies the café availability reading.
  availabilityCl : CN -> Cl = \drink -> mkCl (mkVP have_V2 (mkNP drink)) ;
  -- 杯 counts a serving without distinguishing its vessel. Keep the vessel
  -- as a separate NP and express it through a short imperative, 用 + vessel.
  portion : N -> CN -> {amount, vessel : NP} = \container,drink -> {
    amount = mkNP a_Det (lin CN (drink ** {c = "杯"})) ;
    vessel = mkNP container
    } ;
  specifyVessel : Phr -> NP -> {s : Str} = \request,vessel -> {
    s = request.s ++ "，" ++ (mkUtt (mkImp (mkVP (P.mkV2 "用") vessel))).s
    } ;
  -- Generic Slash3V3 puts its remaining complement before the verb. 给 uses
  -- the double-object order: verb, recipient, theme, with no preposition.
  giveTo : NP -> NP -> VP = \recipient,theme ->
    G.ComplSlash ((G.Slash3V3 L.give_V3 theme) ** {isPre = False}) recipient ;
}
