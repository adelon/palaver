concrete PalaverEverydayEng of PalaverEveryday =
  open SyntaxEng, (P = ParadigmsEng), (L = LexiconEng), (G = GrammarEng), (C = ConstructionEng), (E = ExtendEng) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = NP ; Message = {s : Str} ;
  Preference = Utt ; PersonalName = NP ; Repair = VP ;
  Country, City = NP ;
  SpokenLanguage = NP ;
  Role = {model, answers : CN} ;
  Activity = VP ;
lincat Place = NP ; Location = Adv ; Transport = TransportForms ;
lincat Quantity = {model, answers : Card} ; ShopItem = CN ;
lincat EuroAmount = {model, answers : Card} ;
lincat Pointing = NP ;
lincat ClockTime = {model, answers : Card ; label : Str} ;
lincat Weekday = Adv ** {label : Str} ;
lin
  DrinkLabel drink = mkUtt (mkNP drink) ;
  CountryLabel country = mkUtt country ;
  CityLabel city = mkUtt city ;
  LanguageLabel language = mkUtt language ;
  RoleLabel role = mkUtt (mkNP a_Det role.answers) ;
  ActivityLabel activity = mkUtt (E.GerundNP activity) ;
  TransportLabel mode = mkUtt mode.name ;
  RoomModel count = quantityRequest (roomFor count.model) ;
  RoomAnswers count = let np : NP = roomFor count.answers in variants {quantityRequest np ; mkUtt np} ;
  HelpModel = helpQuestion youSg_Pron i_Pron ;
  HelpAnswers = variants {helpQuestion youSg_Pron i_Pron ; helpQuestion youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion i_Pron youSg_Pron ; helpQuestion i_Pron youPol_Pron} ;
  Monday = weekday (C.weekdayN C.monday_Weekday) (C.weekdayPunctualAdv C.monday_Weekday) ;
  Tuesday = weekday (C.weekdayN C.tuesday_Weekday) (C.weekdayPunctualAdv C.tuesday_Weekday) ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv on_Prep (mkIP which_IDet (P.mkN "day"))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv (P.mkPrep "at") (mkIP (lin IDet (which_IDet ** {s = "what"})) (P.mkN "time"))) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meeting positivePol (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv (P.mkPrep "at") place) ;
  MeetingPlaceAnswers place = meeting positivePol (mkAdv (P.mkPrep "at") place) ;
  MeetingPlaceNegative place = meeting negativePol (mkAdv (P.mkPrep "at") place) ;
  MeetingPlaceShort place = mkUtt (mkAdv (P.mkPrep "at") place) ;
  MorningNine = clockTime "9" "9" "09:00" ;
  AfternoonThree = clockTime "3" "3" "15:00" ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = variants {clockQuestion ; mkUtt (mkQS (mkQCl whatSg_IP (mkNP the_Det (P.mkN "time"))))} ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (clockNumber time.model) ;
  ClockAnswers time = clockReply (clockNumber time.answers) ;
  ClockShort time = variants {mkUtt (clockNumber time.answers) ; {s = time.label}} ;
  CloseBy = this_NP ;
  OverThere = that_NP ;
  IdentificationModel pointing item = identify positivePol pointing item ;
  IdentificationAnswers pointing item = variants {identify positivePol pointing item ; identify positivePol (it_NP) item} ;
  IdentificationNegative pointing item = variants {identify negativePol pointing item ; identify negativePol (it_NP) item} ;
  IdentificationShort item = mkUtt (mkNP a_Det item) ;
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
  TravelTicket = mkCN (P.mkN "travel ticket") ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; mkUtt np} ;
  DestinationModel place = destination i_Pron positivePol place ;
  DestinationAnswers place = destination i_Pron positivePol place ;
  DestinationNegative place = destination i_Pron negativePol place ;
  DestinationShort place = mkUtt (mkAdv to_Prep place) ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv (P.mkPrep "at") place))) ;
  Bus = transportForms (P.mkN "bus") ;
  Train = transportForms L.train_N ;
  TransportQuestion = transportQuestion youSg_Pron ;
  TransportQuestionAnswers = transportQuestion youSg_Pron ;
  TransportModel mode = transport i_Pron positivePol mode.manner ;
  TransportAnswers mode = transport i_Pron positivePol mode.manner ;
  TransportNegative mode = transport i_Pron negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = mkNP the_Det (P.mkN "railway station") ;
  Hotel = mkNP the_Det (P.mkN "hotel") ;
  Toilet = mkNP thePl_Det (P.mkN "toilet") ;
  Near place = mkAdv (P.mkPrep "near") place ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place)) ;
  LocationModel place location = mkUtt (mkS (mkCl place location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "tea") ;
  Coffee = mkCN (P.mkN "coffee") ;
  Glass drink = portion (P.mkN "glass") drink ;
  Cup drink = portion (P.mkN "cup") drink ;
  ServingName serving = mkUtt serving ;
  Request serving = (mkPhr (mkUtt serving) please_Voc) ;
  BriefRequest serving = mkUtt serving ;
  AvailabilityQuestion drink = mkUtt (mkQS (mkCl (mkNP youPl_Pron) have_V2 (mkNP drink))) ;
  AvailableReply drink = mkUtt (mkS (mkCl (mkNP we_Pron) have_V2 (mkNP drink))) ;
  UnavailableReply drink = mkUtt (mkS negativePol (mkCl (mkNP we_Pron) have_V2 (mkNP drink))) ;
  AvailableShort = yes_Utt ;
  UnavailableShort = no_Utt ;
  Like drink = preference positivePol drink ;
  DoNotLike drink = preference negativePol drink ;
  PreferenceModel p = p ;
  PreferenceAnswers p = p ;
  RequestBill = mkPhr (mkUtt bill) please_Voc ;
  BriefBill = mkUtt bill ;
  Lina = mkNP (P.mkPN "Lina") ;
  Omar = mkNP (P.mkPN "Omar") ;
  NameQuestion = nameQuestion youSg_Pron ;
  NameQuestionAnswers = nameQuestion youSg_Pron ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = mkVP (P.mkV2 "repeat") that_NP ;
  SlowerSpeech = mkVP (mkVP (P.mkV "speak" "spoke" "spoken")) (P.mkAdv "more slowly") ;
  RepairModel action = repair action ;
  RepairAnswers action = variants {repair action ; mkUtt (mkImp action)} ;
  FinnishLanguage = C.languageNP C.finnish_Language ;
  GermanLanguage = C.languageNP C.german_Language ;
  EnglishLanguage = C.languageNP C.english_Language ;
  LanguagesQuestion = languagesQuestion youSg_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youSg_Pron ; languagesQuestion youPol_Pron} ;
  LanguageModel language = languageReply i_Pron positivePol language ;
  LanguageAnswers language = languageReply i_Pron positivePol language ;
  LanguageShort language = mkUtt language ;
  LanguageNegative language = languageReply i_Pron negativePol language ;
  Student = {model = mkCN (P.mkN "university student") ; answers = mkCN (P.mkN "university student")} ;
  Teacher = {model = mkCN L.teacher_N ; answers = mkCN L.teacher_N} ;
  RoleQuestion = roleQuestion youSg_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youSg_Pron ; roleQuestion youPol_Pron} ;
  RoleModel role = roleReply i_Pron positivePol role.model ;
  RoleAnswers role = roleReply i_Pron positivePol role.answers ;
  RoleShort role = mkUtt (mkNP a_Det role.answers) ;
  RoleNegative role = roleReply i_Pron negativePol role.answers ;
  Reading = G.UseV L.read_V2 ;
  Walking = mkVP (mkVP L.go_V) (mkAdv for_Prep (mkNP aPl_Det (P.mkN "walk"))) ;
  InterestQuestion = interestQuestion youSg_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youSg_Pron ; interestQuestion youPol_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = interestReply i_Pron positivePol activity ;
  InterestShort activity = mkUtt (E.GerundNP activity) ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN "Finland") ;
  Germany = mkNP (P.mkPN "Germany") ;
  Helsinki = mkNP (P.mkPN "Helsinki") ;
  Berlin = mkNP (P.mkPN "Berlin") ;
  OriginQuestion = originQuestion youSg_Pron ;
  OriginQuestionAnswers = variants {originQuestion youSg_Pron ; originQuestion youPol_Pron} ;
  ResidenceQuestion = residenceQuestion youSg_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youSg_Pron ; residenceQuestion youPol_Pron} ;
  OriginModel country = originReply i_Pron country ;
  OriginAnswers country = variants {originReply i_Pron country ; mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 L.come_V from_Prep) country))} ;
  ResidenceModel city = residenceReply i_Pron in_Prep city ;
  ResidenceAnswers city = residenceReply i_Pron in_Prep city ;
  OriginShort country = variants {mkUtt (mkAdv from_Prep country) ; mkUtt country} ;
  ResidenceShort city = variants {mkUtt (mkAdv in_Prep city) ; mkUtt city} ;
  CountryResidence country = residenceReply i_Pron in_Prep country ;
  CityOrigin city = originReply i_Pron city ;
oper
  TransportForms : Type = {name : NP ; manner : Adv} ;
  transportForms : N -> TransportForms = \noun -> {
    name = mkNP a_Det noun ;
    manner = mkAdv (P.mkPrep "by") (mkNP noun)
    } ;
  roomFor : Card -> NP = \n -> mkNP (mkNP (mkCard "1") (P.mkN "room")) (mkAdv (for_Prep) (mkNP n (L.night_N))) ;
  help_V2 : V2 = P.mkV2 "help" ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP helper) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = we_Pron ;
  meetingVP : VP = G.ProgrVP (mkVP (P.mkV "meet" "met" "met")) ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.mkPrep "at") (clockNumber n) ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (mkIComp (mkIP (lin IDet (which_IDet ** {s = "what"})) (P.mkN "time"))) it_NP)) ;
  clockNumber : Card -> NP = \n -> mkNP (mkNP (mkDet n)) (P.mkAdv "o’clock") ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl (mkVP np))) ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "cost" "cost" "cost") ;
  euro_N : N = (P.mkN "euro" "euros") ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl how8much_IAdv (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Card} = \n ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n)}} ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (mkUtt np) please_Voc ;
  destination : Pron -> Pol -> NP -> Utt = \speaker,pol,place ->
    mkUtt (mkS pol (mkCl (mkNP speaker) want_VV (mkVP (mkVP L.go_V) (mkAdv to_Prep place)))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS futureTense (mkQCl how_IAdv (mkCl (mkNP speaker) L.travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS futureTense pol (mkCl (mkNP speaker) (mkVP (mkVP L.travel_V) mode))) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (speaker)) (L.do_V2))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkNP a_Det role))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkClSlash (mkNP speaker) (mkVPSlash (P.mkVV L.like_V2) (mkVPSlash L.do_V2))))) ;
  interestReply : Pron -> Pol -> VP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) L.like_V2 (E.GerundNP activity))) ;
  languagesQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN L.language_N)) (mkNP speaker) L.speak_V2)) ;
  languageReply : Pron -> Pol -> NP -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP L.speak_V2 language))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IDet L.country_N) (mkNP speaker) (P.mkV2 L.come_V from_Prep))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet L.city_N) (mkNP speaker) (P.mkV2 L.live_V in_Prep))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (mkAdv from_Prep place))) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 L.live_V prep) place)) ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP i_Pron L.name_N) name)) ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIComp whatSg_IP) (mkNP speaker L.name_N))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt (mkImp action)) please_Voc ;
  preference : Pol -> CN -> Utt = \pol,drink ->
    mkUtt (mkS pol (mkCl (mkNP i_Pron) L.like_V2 (mkNP drink))) ;
  bill : NP = mkNP the_Det (P.mkN "bill") ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (G.PartNP (mkCN container) (mkNP drink)) ;
}
