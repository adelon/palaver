concrete PalaverEverydayFin of PalaverEveryday =
  open SyntaxFin, (P = ParadigmsFin), (L = LexiconFin), (G = GrammarFin), (X = ExtraFin), (C = ConstructionFin) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = NP ; Message = {s : Str} ;
  Preference = {model, answers : Utt} ;
  PersonalName = NP ; Repair = {model, answers : VP} ;
  Country, City = NP ;
  SpokenLanguage = NP ;
  Role = {model, answers : CN} ;
  Activity = NP ;
lincat Place = {name : NP ; at,to : Prep} ; Location = Adv ; Transport = TransportForms ;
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
  RoleLabel role = mkUtt (mkNP role.answers) ;
  ActivityLabel activity = mkUtt activity ;
  TransportLabel mode = mkUtt mode.name ;
  RoomModel count = quantityRequest (roomFor count.model) ;
  RoomAnswers count = let np : NP = roomFor count.answers in variants {quantityRequest np ; shortRequest np ; mkUtt np} ;
  HelpModel = politeRequest youSg_Pron (mkVP help_V2 (mkNP i_Pron)) ;
  HelpAnswers = variants {politeRequest youSg_Pron (mkVP help_V2 (mkNP i_Pron)) ; politeRequest youPol_Pron (mkVP help_V2 (mkNP i_Pron)) ; helpQuestion youSg_Pron i_Pron ; helpQuestion youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion i_Pron youSg_Pron ; helpQuestion i_Pron youPol_Pron} ;
  Monday = weekday (C.weekdayN C.monday_Weekday) (C.weekdayPunctualAdv C.monday_Weekday) ;
  Tuesday = weekday (C.weekdayN C.tuesday_Weekday) (C.weekdayPunctualAdv C.tuesday_Weekday) ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place.name) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv (P.mkPrep P.essive) (mkIP which_IDet (P.mkN "päivä"))) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv (P.mkPrep P.illative) (mkIP which_IDet (P.mkN "aika" "ajan" "aikoja" "aikaa"))) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meetingAnswers <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt time.model) ;
  MeetingTimeAnswers time = meetingAnswers (meetingAt time.answers) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt time.answers) ;
  MeetingTimeShort time = mkUtt (meetingAt time.answers) ;
  MeetingPlaceModel place = meeting positivePol (mkAdv place.at place.name) ;
  MeetingPlaceAnswers place = meetingAnswers (mkAdv place.at place.name) ;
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
  TravelTicket = mkCN (P.mkN "matkalippu") ;
  QuantityName count item = mkUtt (mkNP count.model item) ;
  QuantityRequest count item = quantityRequest (mkNP count.model item) ;
  QuantityAnswers count item = let np : NP = mkNP count.answers item in variants {quantityRequest np ; shortRequest np ; mkUtt np} ;
  DestinationModel place = destination (X.ProDrop i_Pron) positivePol (mkAdv place.to place.name) ;
  DestinationAnswers place = variants {destination (X.ProDrop i_Pron) positivePol (mkAdv place.to place.name) ; destination i_Pron positivePol (mkAdv place.to place.name)} ;
  DestinationNegative place = destination (X.ProDrop i_Pron) negativePol (mkAdv place.to place.name) ;
  DestinationShort place = mkUtt (mkAdv place.to place.name) ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP (X.ProDrop i_Pron)) (mkAdv place.at place.name))) ;
  Bus = transportForms (P.mkN "bussi") ;
  Train = transportForms L.train_N ;
  TransportQuestion = transportQuestion youSg_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youSg_Pron ; transportQuestion youPol_Pron} ;
  TransportModel mode = transport (X.ProDrop i_Pron) positivePol mode.manner ;
  TransportAnswers mode = variants {transport (X.ProDrop i_Pron) positivePol mode.manner ; transport i_Pron positivePol mode.manner} ;
  TransportNegative mode = transport (X.ProDrop i_Pron) negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = {name = mkNP (P.mkN "rautatieasema") ; at = P.mkPrep P.adessive ; to = P.mkPrep P.allative} ;
  Hotel = {name = mkNP (P.mkN "hotelli") ; at = P.mkPrep P.inessive ; to = P.mkPrep P.illative} ;
  Toilet = {name = mkNP (P.mkN "vessa") ; at = P.mkPrep P.inessive ; to = P.mkPrep P.illative} ;
  Near place = mkAdv (P.mkPrep "lähellä" P.partitive) place.name ;
  Here = here_Adv ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place.name)) ;
  LocationModel place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place.name location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "tee") ;
  Coffee = mkCN (P.mkN "kahvi") ;
  Glass drink = portion (P.mkN "lasi") drink ;
  Cup drink = portion (P.mkN "kuppi") drink ;
  ServingName serving = mkUtt serving ;
  Request serving = quantityRequest serving ;
  BriefRequest serving = variants {shortRequest serving ; mkUtt serving} ;
  AvailabilityQuestion drink = mkUtt (mkQS (mkCl (mkNP youPl_Pron) (availabilityVP drink))) ;
  AvailableReply drink = mkUtt (mkS (mkCl (mkNP we_Pron) (availabilityVP drink))) ;
  UnavailableReply drink = mkUtt (mkS negativePol (mkCl (mkNP we_Pron) (availabilityVP drink))) ;
  AvailableShort = {s = "on"} ;
  UnavailableShort = {s = "ei ole"} ;
  Like drink = preference positivePol drink ;
  DoNotLike drink = preference negativePol drink ;
  PreferenceModel p = p.model ;
  PreferenceAnswers p = p.answers ;
  RequestBill = quantityRequest bill ;
  BriefBill = variants {shortRequest bill ; mkUtt bill} ;
  Lina = mkNP (P.mkPN "Lina") ;
  Omar = mkNP (P.mkPN "Omar") ;
  NameQuestion = nameQuestion youSg_Pron ;
  NameQuestionAnswers = variants {nameQuestion youSg_Pron ; nameQuestion youPol_Pron} ;
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name)) ;
    mkUtt (mkS (mkCl (mkNP (X.ProDrop i_Pron)) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = {
    model = mkVP (P.mkV "toistaa") ;
    answers = variants {mkVP (P.mkV "toistaa") ; mkVP (P.mkV2 "toistaa") (mkNP it_Pron)}
    } ;
  SlowerSpeech = let action : VP = mkVP (mkVP (P.mkV "puhua")) (P.mkAdv "hitaammin")
    in {model = action ; answers = action} ;
  RepairModel action = politeRequest youSg_Pron action.model ;
  RepairAnswers action = variants {politeRequest youSg_Pron action.answers ; politeRequest youPol_Pron action.answers ; repair action.answers ; mkUtt (mkImp action.answers) ; mkUtt politeImpForm (mkImp action.answers)} ;
  FinnishLanguage = C.languageNP C.finnish_Language ;
  GermanLanguage = C.languageNP C.german_Language ;
  EnglishLanguage = C.languageNP C.english_Language ;
  LanguagesQuestion = languagesQuestion youSg_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youSg_Pron ; languagesQuestion youPol_Pron} ;
  LanguageModel language = languageReply (X.ProDrop i_Pron) positivePol language ;
  LanguageAnswers language = variants {languageReply (X.ProDrop i_Pron) positivePol language ; languageReply i_Pron positivePol language} ;
  LanguageShort language = mkUtt (mkAdv (P.mkPrep P.partitive) language) ;
  LanguageNegative language = languageReply (X.ProDrop i_Pron) negativePol language ;
  Student = {model = mkCN (P.mkN "korkeakouluopiskelija") ; answers = mkCN (P.mkN "korkeakouluopiskelija")} ;
  Teacher = {model = mkCN L.teacher_N ; answers = mkCN L.teacher_N} ;
  RoleQuestion = roleQuestion youSg_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youSg_Pron ; roleQuestion youPol_Pron} ;
  RoleModel role = roleReply (X.ProDrop i_Pron) positivePol role.model ;
  RoleAnswers role = variants {roleReply (X.ProDrop i_Pron) positivePol role.answers ; roleReply i_Pron positivePol role.answers} ;
  RoleShort role = mkUtt (mkNP role.answers) ;
  RoleNegative role = roleReply (X.ProDrop i_Pron) negativePol role.answers ;
  Reading = mkNP (P.mkN "lukeminen") ;
  Walking = mkNP (P.mkN "kävely") ;
  InterestQuestion = interestQuestion youSg_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youSg_Pron ; interestQuestion youPol_Pron} ;
  InterestModel activity = interestReply (X.ProDrop i_Pron) positivePol activity ;
  InterestAnswers activity = variants {interestReply (X.ProDrop i_Pron) positivePol activity ; interestReply i_Pron positivePol activity} ;
  InterestShort activity = mkUtt (mkAdv (P.mkPrep P.elative) activity) ;
  InterestNegative activity = interestReply (X.ProDrop i_Pron) negativePol activity ;
  Finland = mkNP (P.mkPN (P.mkN "Suomi" "Suomen" "Suomia" "Suomea")) ;
  Germany = mkNP (P.mkPN "Saksa") ;
  Helsinki = mkNP (P.mkPN (P.mkN "Helsinki" "Helsingin" "Helsinkejä")) ;
  Berlin = mkNP (P.mkPN "Berliini") ;
  OriginQuestion = originQuestion youSg_Pron ;
  OriginQuestionAnswers = variants {originQuestion youSg_Pron ; originQuestion youPol_Pron} ;
  ResidenceQuestion = residenceQuestion youSg_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youSg_Pron ; residenceQuestion youPol_Pron} ;
  OriginModel country = originReply (X.ProDrop i_Pron) country ;
  OriginAnswers country = variants {originReply (X.ProDrop i_Pron) country ; originReply i_Pron country} ;
  ResidenceModel city = residenceReply (X.ProDrop i_Pron) in_Prep city ;
  ResidenceAnswers city = variants {residenceReply (X.ProDrop i_Pron) in_Prep city ; residenceReply i_Pron in_Prep city} ;
  OriginShort country = mkUtt (mkAdv from_Prep country) ;
  ResidenceShort city = mkUtt (mkAdv in_Prep city) ;
  CountryResidence country = residenceReply (X.ProDrop i_Pron) in_Prep country ;
  CityOrigin city = originReply (X.ProDrop i_Pron) city ;
oper
  TransportForms : Type = {name : NP ; manner : Adv} ;
  transportForms : N -> TransportForms = \noun -> {
    name = mkNP noun ;
    manner = mkAdv (P.mkPrep P.adessive) (mkNP noun)
    } ;
  roomFor : Card -> NP = \n -> mkNP (mkNP (mkCard "1") (P.mkN "huone")) (mkAdv (P.mkPrep P.translative) (mkNP n (L.night_N))) ;
  help_V2 : V2 = P.mkV2 (P.mkV "auttaa" "autan" "auttaa" "auttavat" "auttakaa" "autetaan" "autoin" "autoi" "auttaisi" "auttanut" "autettu" "auttanee") P.partitive ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP (X.ProDrop helper)) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv -> Adv ** {label : Str} = \n,adv ->
    adv ** {label = (mkUtt (mkNP n)).s} ;
  meetingSpeaker : Pron = X.ProDrop we_Pron ;
  meetingVP : VP = mkVP (P.mkV "tavata" "tapaan" "tapaa" "tapaavat" "tavatkaa" "tavataan" "tapasin" "tapasi" "tapaisi" "tavannut" "tavattu" "tavannee") ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.mkPrep "kello" P.nominative) (clockNumber n) ;
  meetingAnswers : Adv -> Utt = \detail -> variants {meeting positivePol detail ;
    mkUtt (mkS (mkCl (mkNP (we_Pron)) (mkVP meetingVP detail)))} ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  clockTime : Str -> Str -> Str -> {model, answers : Card ; label : Str} = \n,alt,label ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n) ; mkCard alt ; mkCard (mkDigits alt)} ; label = label} ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (lin IAdv {s = "paljonko"}) clockSubject)) ;
  clockNumber : Card -> NP = \n -> mkNP (mkDet n) ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl clockSubject np)) ;
  clockSubject : NP = mkNP (P.mkN "kello") ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "maksaa") ;
  euro_N : N = (P.mkN "euro") ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl how8much_IAdv (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  quantity : Str -> {model, answers : Card} = \n ->
    {model = mkCard n ; answers = variants {mkCard n ; mkCard (mkDigits n)}} ;
  quantityRequest : NP -> Utt = \np ->
    mkUtt (mkQS conditionalTense (mkQCl (mkCl (mkNP (X.ProDrop i_Pron)) (P.mkV2 (P.mkV "saada" "sai")) np))) ;
  shortRequest : NP -> {s : Str} = \np -> mkPhr (mkUtt np) (lin Voc {s = "kiitos"}) ;
  destination : Pron -> Pol -> Adv -> Utt = \speaker,pol,goal ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (P.mkVV "haluta") (mkVP (mkVP L.go_V) goal))) ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP (X.ProDrop speaker)) L.travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP L.travel_V) mode))) ;
  -- The open activity question takes a partitive object, not a completed result.
  activityDo_V : V = lin V L.do_V2 ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (X.ProDrop speaker)) (P.mkV2 activityDo_V P.partitive))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkNP role))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkNP (X.ProDrop speaker)) L.like_V2)) ;
  interestReply : Pron -> Pol -> NP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl (mkNP speaker) L.like_V2 activity)) ;
  languagesQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN L.language_N)) (mkNP (X.ProDrop speaker)) L.speak_V2)) ;
  languageReply : Pron -> Pol -> NP -> Utt = \speaker,pol,language ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP L.speak_V2 language))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIAdv from_Prep (mkIP which_IDet L.country_N)) (mkNP (X.ProDrop speaker)))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IDet L.city_N) (mkNP (X.ProDrop speaker)) (P.mkV2 (P.mkV "asua") in_Prep))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (mkAdv from_Prep place))) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 (P.mkV "asua") prep) place)) ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (nameOf i_Pron) name)) ;
  nameOf : Pron -> NP = \speaker -> mkNP (mkDet (X.ProDropPoss speaker)) L.name_N ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIComp whatSg_IP) (nameOf speaker))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt (mkImp action)) (lin Voc {s = "kiitos"}) ;
  politeRequest : Pron -> VP -> Utt = \addressee,action ->
    mkUtt (mkQS conditionalTense (mkQCl (mkCl (mkNP (X.ProDrop addressee)) can_VV action))) ;
  preference : Pol -> CN -> {model, answers : Utt} = \pol,drink ->
    let short : Utt = preferenceUtt pol (X.ProDrop i_Pron) drink ;
        full : Utt = preferenceUtt pol i_Pron drink
    in {model = short ; answers = variants {short ; full}} ;
  preferenceUtt : Pol -> Pron -> CN -> Utt = \pol,speaker,drink ->
    mkUtt (mkS pol (mkCl (mkNP speaker) L.like_V2 (mkNP drink))) ;
  bill : NP = mkNP (P.mkN "lasku") ;
  -- An unspecified supply of a mass substance takes partitive also in positive
  -- clauses. Preserve have_V2's adessive subject while selecting that object case.
  availabilityVP : CN -> VP = \drink -> mkVP (P.mkV2 (P.caseV P.adessive P.vOlla) P.partitive) (mkNP drink) ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (G.PartNP (mkCN container) (mkNP drink)) ;
}
