concrete PalaverEverydayGer of PalaverEveryday =
  open SyntaxGer, (P = ParadigmsGer), (L = LexiconGer), (G = GrammarGer), (I = IrregGer), (C = ConstructionGer), (R = ResGer) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = NP ; Message = {s : Str} ;
  Preference = Utt ; PersonalName = NP ; Repair = VP ;
  Country, City = NP ;
  SpokenLanguage = CN ;
  Role = {model, answers : CN} ;
  Activity = VP ;
lincat Place = {name : NP ; at : Prep} ; Location = Adv ; Transport = TransportForms ;
lincat Quantity = {model, answers : Det} ; ShopItem = CN ;
lincat EuroAmount = {model, answers : Det} ;
lincat Pointing = NP ;
lincat ClockTime = {model, answers : Card ; label : Str} ;
lincat Weekday = Adv ** {label : Str} ;
lin
  DrinkLabel drink = mkUtt (mkNP the_Det drink) ;
  CountryLabel country = mkUtt country ;
  CityLabel city = mkUtt city ;
  LanguageLabel language = mkUtt (mkNP language) ;
  RoleLabel role = mkUtt (mkNP the_Det role.answers) ;
  ActivityLabel activity = mkUtt activity ;
  TransportLabel mode = mkUtt mode.name ;
  RoomModel count = quantityRequest (roomFor count.model) ;
  RoomAnswers count = let np : NP = roomFor count.answers in variants {quantityRequest np ; accusativeUtt np} ;
  HelpModel = helpQuestion youPol_Pron i_Pron ;
  HelpAnswers = variants {helpQuestion youSg_Pron i_Pron ; helpQuestion youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion i_Pron youSg_Pron ; helpQuestion i_Pron youPol_Pron} ;
  Monday = weekday (C.weekdayN C.monday_Weekday) (C.weekdayPunctualAdv C.monday_Weekday) ;
  Tuesday = weekday (C.weekdayN C.tuesday_Weekday) (C.weekdayPunctualAdv C.tuesday_Weekday) ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place.name) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv P.anDat_Prep (mkIP which_IDet (P.mkN "Tag"))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv (P.mkPrep "um" P.accusative) (mkIP which_IDet (P.mkN "Uhrzeit" P.feminine))) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meeting positivePol (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv place.at place.name) ;
  MeetingPlaceAnswers place = meeting positivePol (mkAdv place.at place.name) ;
  MeetingPlaceNegative place = meeting negativePol (mkAdv place.at place.name) ;
  MeetingPlaceShort place = mkUtt (mkAdv place.at place.name) ;
  MorningNine = clockTime "9" "9" "09:00" ;
  AfternoonThree = clockTime "15" "3" "15:00" ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = clockQuestion ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (clockNumber time.model) ;
  ClockAnswers time = clockReply (clockNumber time.answers) ;
  ClockShort time = variants {mkUtt (clockNumber time.answers) ; {s = time.label}} ;
  CloseBy = mkNP (mkNP the_Det) here_Adv ;
  OverThere = mkNP (mkNP the_Det) there_Adv ;
  IdentificationModel pointing item = identify pointing (mkNP a_Det item) ;
  IdentificationAnswers pointing item = variants {identify pointing (mkNP a_Det item) ; identify (mkNP the_Det) (mkNP a_Det item)} ;
  IdentificationNegative pointing item = variants {identify pointing (mkNP no_Quant singularNum item) ; identify (mkNP the_Det) (mkNP no_Quant singularNum item)} ;
  IdentificationShort item = mkUtt (mkNP a_Det item) ;
  ItemName item = mkUtt (mkNP a_Det item) ;
  OneEuro = {model = a_Det ; answers = variants {a_Det ; oneDigit}} ;
  TwoEuros = quantity "2" ;
  FiveEuros = quantity "5" ;
  TenEuros = quantity "10" ;
  PriceQuestion count item = priceQuestion (mkNP count.model item) ;
  PriceQuestionAnswers count item = priceQuestion (mkNP count.answers item) ;
  PriceModel count item amount = priceReply (mkNP count.model item) (mkNP amount.model euro_N) ;
  PriceAnswers count item amount = priceReply (mkNP count.answers item) (mkNP amount.answers euro_N) ;
  PriceShort amount = accusativeUtt (mkNP amount.answers euro_N) ;
  One = {model = a_Det ; answers = variants {a_Det ; oneDigit}} ;
  Two = quantity "2" ;
  Three = quantity "3" ;
  Apple = mkCN L.apple_N ;
  TravelTicket = mkCN (P.mkN "Fahrkarte" "Fahrkarten" P.feminine) ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; accusativeUtt np} ;
  DestinationModel place = destination i_Pron positivePol place.name ;
  DestinationAnswers place = destination i_Pron positivePol place.name ;
  DestinationNegative place = destination i_Pron negativePol place.name ;
  DestinationShort place = mkUtt (mkAdv P.zu_Prep place.name) ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv place.at place.name))) ;
  Bus = transportForms (P.mkN "Bus" "Busse" P.masculine) ;
  Train = transportForms L.train_N ;
  TransportQuestion = transportQuestion youPol_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youPol_Pron ; transportQuestion youSg_Pron} ;
  TransportModel mode = transport i_Pron positivePol mode.manner ;
  TransportAnswers mode = transport i_Pron positivePol mode.manner ;
  TransportNegative mode = transport i_Pron negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = {name = mkNP the_Det (P.mkN "Bahnhof" "Bahnhöfe" P.masculine) ; at = P.anDat_Prep} ;
  Hotel = {name = mkNP the_Det (P.mkN "Hotel" "Hotels" P.neuter) ; at = P.inDat_Prep} ;
  Toilet = {name = mkNP the_Det (P.mkN "Toilette" "Toiletten" P.feminine) ; at = P.mkPrep "auf" P.dative} ;
  Near place = mkAdv (P.mkPrep "in der Nähe" P.genitive) place.name ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place.name)) ;
  LocationModel place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place.name location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "Tee" "Tees" P.masculine) ;
  Coffee = mkCN (P.mkN "Kaffee" "Kaffees" P.masculine) ;
  Glass drink = portion (P.mkN "Glas" "Gläser" P.neuter) drink ;
  Cup drink = portion (P.mkN "Tasse" "Tassen" P.feminine) drink ;
  ServingName serving = mkUtt serving ;
  Request serving = (mkPhr (mkUtt serving) please_Voc) ;
  BriefRequest serving = mkUtt serving ;
  AvailabilityQuestion drink = mkUtt (mkQS (mkCl (mkNP youPol_Pron) have_V2 (mkNP drink))) ;
  AvailableReply drink = mkUtt (mkS (mkCl (mkNP we_Pron) have_V2 (mkNP drink))) ;
  UnavailableReply drink = mkUtt (mkS (mkCl (mkNP we_Pron) have_V2 (mkNP no_Quant singularNum drink))) ;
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
  NameQuestion = nameQuestion youPol_Pron ;
  NameQuestionAnswers = variants {nameQuestion youPol_Pron ; nameQuestion youSg_Pron} ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = mkVP (P.mkV2 "wiederholen") (mkNP the_Det) ;
  SlowerSpeech = mkVP (mkVP I.sprechen_V) (P.mkAdv "langsamer") ;
  RepairModel action = repair action ;
  RepairAnswers action = variants {repair action ; mkPhr (mkUtt (mkImp action)) please_Voc ; mkUtt politeImpForm (mkImp action) ; mkUtt (mkImp action)} ;
  FinnishLanguage = C.languageCN C.finnish_Language ;
  GermanLanguage = C.languageCN C.german_Language ;
  EnglishLanguage = C.languageCN C.english_Language ;
  LanguagesQuestion = languagesQuestion youPol_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youPol_Pron ; languagesQuestion youSg_Pron} ;
  LanguageModel language = languageReply i_Pron positivePol (mkNP language) ;
  LanguageAnswers language = languageReply i_Pron positivePol (mkNP language) ;
  LanguageShort language = mkUtt (mkNP language) ;
  LanguageNegative language = languageReply i_Pron positivePol (mkNP no_Quant singularNum language) ;
  Student = {model = mkCN L.student_N ; answers = variants {mkCN L.student_N ; mkCN (P.mkN "Studentin" "Studentinnen" P.feminine)}} ;
  Teacher = {model = mkCN L.teacher_N ; answers = variants {mkCN L.teacher_N ; mkCN (P.mkN "Lehrerin" "Lehrerinnen" P.feminine)}} ;
  RoleQuestion = roleQuestion youPol_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youPol_Pron ; roleQuestion youSg_Pron} ;
  RoleModel role = roleReply i_Pron positivePol role.model ;
  RoleAnswers role = roleReply i_Pron positivePol role.answers ;
  RoleShort role = mkUtt (mkNP role.answers) ;
  RoleNegative role = mkUtt (mkS (mkCl (mkNP i_Pron) (mkNP no_Quant singularNum role.answers))) ;
  Reading = G.UseV L.read_V2 ;
  Walking = mkVP (P.compoundV "spazieren" I.gehen_V) ;
  InterestQuestion = interestQuestion youPol_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youPol_Pron ; interestQuestion youSg_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = interestReply i_Pron positivePol activity ;
  InterestShort activity = mkUtt activity ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN "Finnland") ;
  Germany = mkNP (P.mkPN "Deutschland") ;
  Helsinki = mkNP (P.mkPN "Helsinki") ;
  Berlin = mkNP (P.mkPN "Berlin") ;
  OriginQuestion = originQuestion youPol_Pron ;
  OriginQuestionAnswers = variants {originQuestion youPol_Pron ; originQuestion youSg_Pron} ;
  ResidenceQuestion = residenceQuestion youPol_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youPol_Pron ; residenceQuestion youSg_Pron} ;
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
    name = mkNP the_Det noun ;
    manner = mkAdv with_Prep (mkNP the_Det noun)
    } ;
  roomFor : Det -> NP = \n -> mkNP (mkNP (a_Det) (P.mkN "Zimmer" "Zimmer" P.neuter)) (mkAdv (P.mkPrep "für" P.accusative) (mkNP n (L.night_N))) ;
  help_V2 : V2 = P.mkV2 I.helfen_V P.dative ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP helper) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = we_Pron ;
  meetingVP : VP = mkVP (P.reflV I.treffen_V P.accusative) ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.mkPrep "um" P.accusative) (clockNumber n) ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (mkIAdv how_IAdv (P.mkAdv "spät")) it_NP)) ;
  clockNumber : Card -> NP = \n -> mkNP n hour_N ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl (mkVP np))) ;
  hour_N : N = P.mkN "Uhr" "Uhr" "Uhr" "Uhr" "Uhr" "Uhr" P.feminine ;
  identify : NP -> NP -> Utt = \pointing,description -> mkUtt (mkS (mkCl pointing description)) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "kosten") ;
  euro_N : N = (P.mkN "Euro" "Euro" "Euro" "Euros" "Euro" "Euro" P.masculine) ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl (P.mkIAdv "wie viel") (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Det} = \n ->
    {model = mkDet (mkCard n) ; answers = variants {mkDet (mkCard n) ; mkDet (mkCard (mkDigits n))}} ;
  -- IndefArt + numeral one deliberately yields "ein einziger" in the RGL.
  -- A plain request uses the article; written 1 is an uninflected determiner.
  oneDigit : Det = a_Det ** {s,sp = \\_,_,_ => "1" ; a = R.Strong} ;
  accusativeUtt : NP -> Utt = \np -> mkUtt (mkAdv P.accPrep np) ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (accusativeUtt np) please_Voc ;
  -- A directional complement licenses wollen without an infinitive; this
  -- states the goal without selecting walking (gehen) or a vehicle (fahren).
  destination : Pron -> Pol -> NP -> Utt = \speaker,pol,place ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP I.wollen_V) (mkAdv P.zu_Prep place)))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP speaker) L.travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP L.travel_V) mode))) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (speaker)) (P.mkV2 "machen"))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkNP role))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkClSlash (mkNP speaker) (G.AdVVPSlash (lin AdV {s = "gern"}) (mkVPSlash (P.mkV2 "machen")))))) ;
  interestReply : Pron -> Pol -> VP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (lin AdV {s = "gern"}) activity))) ;
  languagesQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN L.language_N)) (mkNP speaker) L.speak_V2)) ;
  languageReply : Pron -> Pol -> NP -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP L.speak_V2 language))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IDet L.country_N) (mkNP speaker) (P.mkV2 L.come_V from_Prep))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet L.city_N) (mkNP speaker) (P.mkV2 (P.mkV "wohnen") in_Prep))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 L.come_V from_Prep) place)) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 (P.mkV "wohnen") prep) place)) ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 I.heißen_V) name)) ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP speaker) I.heißen_V))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt politeImpForm (mkImp action)) please_Voc ;
  preference : Pol -> CN -> Utt = \pol,drink ->
    mkUtt (mkS pol (mkCl (mkNP i_Pron) L.like_V2 (mkNP drink))) ;
  bill : NP = mkNP the_Det (P.mkN "Rechnung" "Rechnungen" P.feminine) ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (mkCN (mkCN container) (mkNP drink)) ;
}
