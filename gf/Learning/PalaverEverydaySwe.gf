concrete PalaverEverydaySwe of PalaverEveryday =
  open SyntaxSwe, (P = ParadigmsSwe), (L = LexiconSwe), (G = GrammarSwe), (C = ConstructionSwe), (E = ExtendSwe) in {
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
  MeetingDayQuestion = meetingQuestion (mkIAdv (P.mkPrep "") (mkIP which_IDet (P.mkN "dag"))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv (P.mkPrep "") (mkIP which_IDet (P.mkN "tid"))) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meeting positivePol (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv (P.mkPrep "på") place) ;
  MeetingPlaceAnswers place = meeting positivePol (mkAdv (P.mkPrep "på") place) ;
  MeetingPlaceNegative place = meeting negativePol (mkAdv (P.mkPrep "på") place) ;
  MeetingPlaceShort place = mkUtt (mkAdv (P.mkPrep "på") place) ;
  MorningNine = clockTime "9" "9" "09:00" ;
  AfternoonThree = clockTime "3" "15" "15:00" ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = variants {clockQuestion ; mkUtt (mkQS (mkQCl how8much_IAdv clockSubject))} ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (clockNumber time.model) ;
  ClockAnswers time = clockReply (clockNumber time.answers) ;
  ClockShort time = variants {mkUtt (clockNumber time.answers) ; {s = time.label}} ;
  CloseBy = this_NP ;
  OverThere = that_NP ;
  IdentificationModel pointing item = identify positivePol pointing item ;
  IdentificationAnswers pointing item = variants {identify positivePol pointing item ; identify positivePol (mkNP it_Pron) item} ;
  IdentificationNegative pointing item = variants {identify negativePol pointing item ; identify negativePol (mkNP it_Pron) item} ;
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
  TravelTicket = mkCN (P.mkN "biljett" "biljetter") ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; mkUtt np} ;
  DestinationModel place = destination i_Pron positivePol place ;
  DestinationAnswers place = destination i_Pron positivePol place ;
  DestinationNegative place = destination i_Pron negativePol place ;
  DestinationShort place = mkUtt (mkAdv to_Prep place) ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv on_Prep place))) ;
  Bus = transportForms (P.mkN "buss" "bussar") ;
  Train = transportForms L.train_N ;
  TransportQuestion = transportQuestion youSg_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youSg_Pron ; transportQuestion youPol_Pron} ;
  TransportModel mode = transport i_Pron positivePol mode.manner ;
  TransportAnswers mode = transport i_Pron positivePol mode.manner ;
  TransportNegative mode = transport i_Pron negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = mkNP the_Det (P.mkN "järnvägsstation" "järnvägsstationer") ;
  Hotel = mkNP the_Det (P.mkN "hotell" "hotell") ;
  Toilet = mkNP the_Det (P.mkN "toalett" "toaletter") ;
  Near place = mkAdv (P.mkPrep "nära") place ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place)) ;
  LocationModel place location = mkUtt (mkS (mkCl place location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "te" "teer") ;
  Coffee = mkCN (P.mkN "kaffe" "kaffen") ;
  Glass drink = portion (P.mkN "glas" "glas") drink ;
  Cup drink = portion (P.mkN "kopp" "koppar") drink ;
  ServingName serving = mkUtt serving ;
  Request serving = (mkPhr (mkUtt serving) (lin Voc {s = "tack"})) ;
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
  RequestBill = mkPhr (mkUtt bill) (lin Voc {s = "tack"}) ;
  BriefBill = mkUtt bill ;
  Lina = mkNP (P.mkPN "Lina") ;
  Omar = mkNP (P.mkPN "Omar") ;
  NameQuestion = nameQuestion youSg_Pron ;
  NameQuestionAnswers = variants {nameQuestion youSg_Pron ; nameQuestion youPol_Pron} ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = mkVP (P.mkV2 "upprepa") (mkNP it_Pron) ;
  SlowerSpeech = mkVP (mkVP (P.mkV "tala")) (P.mkAdv "långsammare") ;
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
  Student = {model = mkCN (P.mkN "högskolestudent" "högskolestudenter") ; answers = mkCN (P.mkN "högskolestudent" "högskolestudenter")} ;
  Teacher = {model = mkCN L.teacher_N ; answers = mkCN L.teacher_N} ;
  RoleQuestion = roleQuestion youSg_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youSg_Pron ; roleQuestion youPol_Pron} ;
  RoleModel role = roleReply i_Pron positivePol role.model ;
  RoleAnswers role = roleReply i_Pron positivePol role.answers ;
  RoleShort role = mkUtt (mkNP role.answers) ;
  RoleNegative role = roleReply i_Pron negativePol role.answers ;
  Reading = G.UseV L.read_V2 ;
  Walking = mkVP (P.mkV "promenerar") ;
  InterestQuestion = interestQuestion youSg_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youSg_Pron ; interestQuestion youPol_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = interestReply i_Pron positivePol activity ;
  InterestShort activity = mkUtt (E.GerundNP activity) ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN "Finland") ;
  Germany = mkNP (P.mkPN "Tyskland") ;
  Helsinki = mkNP (P.mkPN "Helsingfors") ;
  Berlin = mkNP (P.mkPN "Berlin") ;
  OriginQuestion = originQuestion youSg_Pron ;
  OriginQuestionAnswers = variants {originQuestion youSg_Pron ; originQuestion youPol_Pron} ;
  ResidenceQuestion = residenceQuestion youSg_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youSg_Pron ; residenceQuestion youPol_Pron} ;
  OriginModel country = originReply i_Pron country ;
  OriginAnswers country = variants {originReply i_Pron country ; mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv from_Prep country)))} ;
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
    manner = mkAdv with_Prep (mkNP noun)
    } ;
  roomFor : Card -> NP = \n -> mkNP (mkNP (mkCard "1") (P.mkN "rum" "rummet" "rum" "rummen")) (mkAdv (P.mkPrep "för") (mkNP n (L.night_N))) ;
  help_V2 : V2 = P.mkV2 (P.mkV "hjälper") ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP helper) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = we_Pron ;
  meetingVP : VP = mkVP (P.depV (P.mkV "se" "ser" "se" "såg" "sett" "sedd")) ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.mkPrep "klockan") (clockNumber n) ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl whatSg_IP clockSubject)) ;
  clockNumber : Card -> NP = \n -> mkNP (mkDet n) ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl clockSubject np)) ;
  clockSubject : NP = mkNP the_Det (P.mkN "klocka") ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "kostar") ;
  euro_N : N = (P.mkN "euro" "euron" "euro" "eurorna" P.utrum) ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl how8much_IAdv (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Card} = \n ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n)}} ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (mkUtt np) (lin Voc {s = "tack"}) ;
  destination : Pron -> Pol -> NP -> Utt = \speaker,pol,place ->
    mkUtt (mkS pol (mkCl (mkNP speaker) want_VV (mkVP (mkVP L.come_V) (mkAdv to_Prep place)))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP speaker) L.travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP L.travel_V) mode))) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (speaker)) (L.do_V2))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (E.CompBareCN role)))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkClSlash (mkNP speaker) (mkVPSlash (P.mkVV (P.mkV "gillar")) (mkVPSlash L.do_V2))))) ;
  interestReply : Pron -> Pol -> VP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) L.like_V2 (E.GerundNP activity))) ;
  languagesQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN L.language_N)) (mkNP speaker) L.speak_V2)) ;
  languageReply : Pron -> Pol -> NP -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP L.speak_V2 language))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IDet L.country_N) (mkNP speaker) (P.mkV2 L.come_V from_Prep))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet L.city_N) (mkNP speaker) (P.mkV2 (P.mkV "bo" "bodde" "bott") in_Prep))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 L.come_V from_Prep) place)) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 (P.mkV "bo" "bodde" "bott") prep) place)) ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 (P.mkV "heter")) name)) ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP speaker) (P.mkV2 (P.mkV "heter")))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt (mkImp action)) (lin Voc {s = "tack"}) ;
  preference : Pol -> CN -> Utt = \pol,drink ->
    mkUtt (mkS pol (mkCl (mkNP i_Pron) L.like_V2 (mkNP drink))) ;
  bill : NP = mkNP the_Det (P.mkN "nota" "notor") ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (G.PartNP (mkCN container) (mkNP drink)) ;
}
