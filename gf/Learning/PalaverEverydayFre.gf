concrete PalaverEverydayFre of PalaverEveryday =
  open SyntaxFre, (P = ParadigmsFre), (L = LexiconFre), (G = GrammarFre), (E = ExtendFre), (X = ExtraFre), (C = ConstructionFre), (R = ResFre), (CR = CommonRomance) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = NP ; Message = {s : Str} ;
  Preference = Utt ; PersonalName = NP ; Repair = VP ;
  Country, City = NP ;
  SpokenLanguage = CN ;
  Role = {model, answers : CN} ;
  Activity = VP ;
lincat Place = NP ; Location = Adv ; Transport = TransportForms ;
lincat Quantity = {model, answers : Card} ; ShopItem = CN ;
lincat EuroAmount = {model, answers : Card} ;
lincat Pointing = NP ;
lincat ClockTime = {model, answers : Card ; label : Str} ;
lincat Weekday = Adv ** {label : Str} ;
lin
  DrinkLabel drink = mkUtt (mkNP the_Det drink) ;
  CountryLabel country = mkUtt country ;
  CityLabel city = mkUtt city ;
  LanguageLabel language = mkUtt (mkNP the_Det language) ;
  RoleLabel role = mkUtt (mkNP a_Det role.answers) ;
  ActivityLabel activity = mkUtt activity ;
  TransportLabel mode = mkUtt mode.name ;
  RoomModel count = quantityRequest (roomFor count.model) ;
  RoomAnswers count = let np : NP = roomFor count.answers in variants {quantityRequest np ; mkUtt np} ;
  HelpModel = helpQuestion can_VV youPol_Pron i_Pron ;
  HelpAnswers = variants {helpQuestion can_VV youSg_Pron i_Pron ; helpQuestion can_VV youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion offerCan_VV i_Pron youSg_Pron ; helpQuestion offerCan_VV i_Pron youPol_Pron} ;
  Monday = weekday (C.weekdayN C.monday_Weekday) (C.weekdayPunctualAdv C.monday_Weekday) ;
  Tuesday = weekday (C.weekdayN C.tuesday_Weekday) (C.weekdayPunctualAdv C.tuesday_Weekday) ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv (P.mkPrep "") (mkIP which_IDet (P.mkN "jour" P.masculine))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv to_Prep (mkIP which_IDet hour_N)) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meeting positivePol (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv to_Prep place) ;
  MeetingPlaceAnswers place = meeting positivePol (mkAdv to_Prep place) ;
  MeetingPlaceNegative place = meeting negativePol (mkAdv to_Prep place) ;
  MeetingPlaceShort place = mkUtt (mkAdv to_Prep place) ;
  MorningNine = clockTime "9" "9" "09:00" ;
  AfternoonThree = clockTime "15" "3" "15:00" ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = clockQuestion ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (clockNumber time.model) ;
  ClockAnswers time = clockReply (clockNumber time.answers) ;
  ClockShort time = variants {mkUtt (clockNumber time.answers) ; {s = time.label}} ;
  CloseBy = mkNP X.ce_Pron ;
  OverThere = mkNP X.ce_Pron ;
  IdentificationModel pointing item = identify positivePol pointing item ;
  IdentificationAnswers pointing item = identify positivePol pointing item ;
  IdentificationNegative pointing item = identify negativePol pointing item ;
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
  TravelTicket = mkCN (P.mkN "billet" P.masculine) ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; mkUtt np} ;
  DestinationModel place = destination i_Pron positivePol place ;
  DestinationAnswers place = destination i_Pron positivePol place ;
  DestinationNegative place = destination i_Pron negativePol place ;
  DestinationShort place = mkUtt (mkAdv P.dative place) ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv P.dative place))) ;
  Bus = transportForms (P.mkN "bus" "bus" P.masculine) ;
  Train = transportForms L.train_N ;
  TransportQuestion = transportQuestion youPol_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youPol_Pron ; transportQuestion youSg_Pron} ;
  TransportModel mode = transport i_Pron positivePol mode.manner ;
  TransportAnswers mode = transport i_Pron positivePol mode.manner ;
  TransportNegative mode = transport i_Pron negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = mkNP the_Det (P.mkN "gare" P.feminine) ;
  Hotel = mkNP the_Det (P.mkN "hôtel" P.masculine) ;
  Toilet = mkNP thePl_Det (P.mkN "toilette" P.feminine) ;
  Near place = mkAdv (P.mkPrep "près" P.genitive) place ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place)) ;
  LocationModel place location = mkUtt (mkS (mkCl place location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "thé" P.masculine) ;
  Coffee = mkCN (P.mkN "café" P.masculine) ;
  Glass drink = portion (P.mkN "verre" P.masculine) drink ;
  Cup drink = portion (P.mkN "tasse" P.feminine) drink ;
  ServingName serving = mkUtt serving ;
  Request serving = (mkPhr (mkUtt serving) please_Voc) ;
  BriefRequest serving = mkUtt serving ;
  AvailabilityQuestion drink = mkUtt (mkQS (mkCl (mkNP youPol_Pron) have_V2 (mkNP drink))) ;
  AvailableReply drink = mkUtt (mkS (mkCl (mkNP we_Pron) have_V2 (mkNP drink))) ;
  -- Negative mass objects use de/d', without the positive partitive article.
  UnavailableReply drink = mkUtt (mkS negativePol (mkCl (mkNP we_Pron) have_V2 (mkNP E.de_Quant singularNum drink))) ;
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
  NameQuestionAnswers = variants {nameQuestion youPol_Pron ; nameQuestion youSg_Pron ; spokenNameQuestion youPol_Pron ; spokenNameQuestion youSg_Pron} ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = mkVP (P.mkV2 "répéter") (E.UseDAP (G.DetDAP this_Det)) ;
  SlowerSpeech = mkVP (mkVP (P.mkV "parler")) (P.mkAdv "plus lentement") ;
  RepairModel action = repair action ;
  RepairAnswers action = variants {repair action ; mkPhr (mkUtt (mkImp action)) familiarPlease ; mkUtt politeImpForm (mkImp action) ; mkUtt (mkImp action)} ;
  FinnishLanguage = C.languageCN C.finnish_Language ;
  GermanLanguage = C.languageCN C.german_Language ;
  EnglishLanguage = C.languageCN C.english_Language ;
  LanguagesQuestion = languagesQuestion youPol_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youPol_Pron ; languagesQuestion youSg_Pron} ;
  LanguageModel language = languageReply i_Pron positivePol language ;
  LanguageAnswers language = variants {languageReply i_Pron positivePol language ; mkUtt (mkS (mkCl (mkNP i_Pron) L.speak_V2 (mkNP the_Det language)))} ;
  LanguageShort language = variants {mkUtt (X.PrepCN (P.mkPrep "") language) ; mkUtt (mkNP the_Det language)} ;
  LanguageNegative language = languageReply i_Pron negativePol language ;
  Student = {model = mkCN L.student_N ; answers = variants {mkCN L.student_N ; mkCN (P.mkN "étudiante" P.feminine)}} ;
  Teacher = {model = mkCN (P.mkN "enseignant" P.masculine) ; answers = variants {mkCN (P.mkN "enseignant" P.masculine) ; mkCN (P.mkN "enseignante" P.feminine)}} ;
  RoleQuestion = roleQuestion youPol_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youPol_Pron ; roleQuestion youSg_Pron} ;
  RoleModel role = roleReply i_Pron positivePol role.model ;
  RoleAnswers role = roleReply i_Pron positivePol role.answers ;
  RoleShort role = mkUtt (X.PrepCN (P.mkPrep "") role.answers) ;
  RoleNegative role = roleReply i_Pron negativePol role.answers ;
  Reading = G.UseV L.read_V2 ;
  Walking = mkVP (P.reflV (P.mkV "promener")) ;
  InterestQuestion = interestQuestion youPol_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youPol_Pron ; interestQuestion youSg_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = interestReply i_Pron positivePol activity ;
  -- A first-person answer needs me promener; generic UttVP selects se promener.
  InterestShort activity = lin Utt {s = R.infVP activity CR.RPos i_Pron.a} ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN "Finlande") ;
  Germany = mkNP (P.mkPN "Allemagne") ;
  Helsinki = mkNP (P.mkPN "Helsinki") ;
  Berlin = mkNP (P.mkPN "Berlin") ;
  OriginQuestion = originQuestion youPol_Pron ;
  OriginQuestionAnswers = variants {originQuestion youPol_Pron ; originQuestion youSg_Pron} ;
  ResidenceQuestion = residenceQuestion youPol_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youPol_Pron ; residenceQuestion youSg_Pron} ;
  OriginModel country = originReply i_Pron country ;
  OriginAnswers country = variants {originReply i_Pron country ; mkUtt (mkS (mkCl (mkNP i_Pron) (mkAdv from_Prep country)))} ;
  ResidenceModel city = residenceReply i_Pron (P.mkPrep "à") city ;
  ResidenceAnswers city = residenceReply i_Pron (P.mkPrep "à") city ;
  OriginShort country = mkUtt (mkAdv from_Prep country) ;
  ResidenceShort city = mkUtt (mkAdv (P.mkPrep "à") city) ;
  CountryResidence country = residenceReply i_Pron (P.mkPrep "en") country ;
  CityOrigin city = originReply i_Pron city ;
oper
  TransportForms : Type = {name : NP ; manner : Adv} ;
  transportForms : N -> TransportForms = \noun -> {
    name = mkNP the_Det noun ;
    manner = X.PrepCN (P.mkPrep "en") (mkCN noun)
    } ;
  roomFor : Card -> NP = \n -> mkNP (mkNP (mkCard "1") (P.mkN "chambre" P.feminine)) (mkAdv (for_Prep) (mkNP n (L.night_N))) ;
  help_V2 : V2 = P.mkV2 (P.mkV "aider") ;
  offerCan_VV : VV = can_VV ** {s = table {
    CR.VFin (CR.VPres CR.Indic) CR.Sg CR.P1 => "puis" ;
    form => can_VV.s ! form
    }} ;
  helpQuestion : VV -> Pron -> Pron -> Utt = \modal,helper,recipient ->
    mkUtt (mkQS (X.InvQuestCl (mkCl (mkNP helper) modal (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = we_Pron ;
  meetingVP : VP = mkVP (P.reflV (P.mkV "retrouver")) ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (X.InvQuestIAdvCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv to_Prep (clockNumber n) ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (mkIComp (mkIP which_IDet hour_N)) (mkNP he_Pron))) ;
  clockNumber : Card -> NP = \n -> mkNP n hour_N ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl (mkVP np))) ;
  hour_N : N = P.mkN "heure" P.feminine ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "coûter") ;
  euro_N : N = (P.mkN "euro" P.masculine) ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (X.InvQuestIAdvCl how8much_IAdv (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Card} = \n ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n)}} ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (mkUtt np) please_Voc ;
  destination : Pron -> Pol -> NP -> Utt = \speaker,pol,place ->
    mkUtt (mkS pol (mkCl (mkNP speaker) want_VV (mkVP (mkVP L.go_V) (mkAdv P.dative place)))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS futureTense (X.InvQuestIAdvCl how_IAdv (mkCl (mkNP speaker) L.travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS futureTense pol (mkCl (mkNP speaker) (mkVP (mkVP L.travel_V) mode))) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (speaker)) (L.do_V2))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (X.PrepCN (P.mkPrep "") role))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkClSlash (mkNP speaker) (mkVPSlash (P.mkVV (P.mkV "aimer")) (mkVPSlash L.do_V2))))) ;
  interestReply : Pron -> Pol -> VP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (P.mkVV (P.mkV "aimer")) activity))) ;
  languagesQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN L.language_N)) (mkNP speaker) L.speak_V2)) ;
  languageReply : Pron -> Pol -> CN -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP (P.mkV "parler")) (X.PrepCN (P.mkPrep "") language)))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IDet L.country_N) (mkNP speaker) (P.mkV2 L.come_V from_Prep))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet L.city_N) (mkNP speaker) (P.mkV2 (P.mkV "habiter") (P.mkPrep "dans")))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 L.come_V from_Prep) place)) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 (P.mkV "habiter") prep) place)) ;
  familiarPlease : Voc = lin Voc {s = "s'il te plaît"} ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP i_Pron) (P.mkV2 name_V) name)) ;
  name_V : V = P.reflV (P.mkV "appeler") ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (X.InvQuestIAdvCl how_IAdv (mkCl (mkNP speaker) name_V))) ;
  spokenNameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP speaker) name_V))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt politeImpForm (mkImp action)) please_Voc ;
  -- A generic preference keeps the definite article under either polarity.
  preference : Pol -> CN -> Utt = \pol,drink ->
    mkUtt (mkS pol (mkCl (mkNP i_Pron) L.like_V2 (mkNP the_Det drink))) ;
  bill : NP = mkNP the_Det (P.mkN "addition" P.feminine) ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (G.PartNP (mkCN container) (mkNP drink)) ;
}
