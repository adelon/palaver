concrete PalaverEverydayCze of PalaverEveryday =
  open SyntaxCze, Prelude, (P = ParadigmsCze), (L = LexiconCze), (G = GrammarCze), (E = ExtendCze), (X = ExtraCze), (R = ResCze) in {
flags coding=utf8 ;
lincat Drink = CN ; Serving = NP ; Message = {s : Str} ;
  Preference = {model, answers : Utt} ;
  PersonalName = NP ; Repair = VP ;
  Country, City = NP ;
  SpokenLanguage = {name : NP ; spoken : Adv} ;
  Role = {model, answers : CN} ;
  Activity = NP ;
lincat Place = PlaceForms ; Location = Adv ; Transport = TransportForms ;
lincat Quantity = CountForms ; ShopItem = CN ;
lincat EuroAmount = CountForms ;
lincat Pointing = NP ;
lincat ClockTime = CountForms ** {label : Str} ;
lincat Weekday = Adv ** {label : Str} ;
lin
  DrinkLabel drink = mkUtt (mkNP drink) ;
  CountryLabel country = mkUtt country ;
  CityLabel city = mkUtt city ;
  LanguageLabel language = mkUtt language.name ;
  RoleLabel role = mkUtt (mkNP role.answers) ;
  ActivityLabel activity = mkUtt activity ;
  TransportLabel mode = mkUtt mode.name ;
  RoomModel count = quantityRequest (roomFor <lin Card count : Card>) ;
  RoomAnswers count = let np : NP = roomFor <lin Card (count ** {s = variants {count.s ; count.digits}}) : Card> in variants {quantityRequest np ; E.UttAccNP np} ;
  HelpModel = helpQuestion youPol_Pron i_Pron ;
  HelpAnswers = variants {helpQuestion youSg_Pron i_Pron ; helpQuestion youPol_Pron i_Pron ; repair (mkVP help_V2 (mkNP i_Pron))} ;
  HelpOffer = variants {helpQuestion i_Pron youSg_Pron ; helpQuestion i_Pron youPol_Pron} ;
  Monday = weekday (P.staveniN "pondělí") ;
  Tuesday = weekday (P.staveniN "úterý") ;
  WeekdayLabel day = {s = day.label} ;
  PlaceLabel place = mkUtt (place.name) ;
  MeetingDayQuestion = meetingQuestion (mkIAdv (P.mkPrep P.accusative) (mkIP which_IDet day_N)) ;
  MeetingTimeQuestion = meetingQuestion (mkIAdv (P.v_Prep P.accusative) (mkIP how8many_IDet hour_N)) ;
  MeetingPlaceQuestion = meetingQuestion (where_IAdv) ;
  MeetingDayModel day = meeting positivePol <lin Adv day : Adv> ;
  MeetingDayAnswers day = meetingAnswers <lin Adv day : Adv> ;
  MeetingDayNegative day = meeting negativePol <lin Adv day : Adv> ;
  MeetingDayShort day = mkUtt <lin Adv day : Adv> ;
  MeetingTimeModel time = meeting positivePol (meetingAt <lin Card time : Card>) ;
  MeetingTimeAnswers time = meetingAnswers (meetingAt <lin Card (time ** {s = variants {time.s ; time.digits}}) : Card>) ;
  MeetingTimeNegative time = meeting negativePol (meetingAt <lin Card (time ** {s = variants {time.s ; time.digits}}) : Card>) ;
  MeetingTimeShort time = mkUtt (meetingAt <lin Card (time ** {s = variants {time.s ; time.digits}}) : Card>) ;
  MeetingPlaceModel place = meeting positivePol (place.at) ;
  MeetingPlaceAnswers place = meetingAnswers (place.at) ;
  MeetingPlaceNegative place = meeting negativePol (place.at) ;
  MeetingPlaceShort place = mkUtt (place.at) ;
  MorningNine = quantity "9" ** {label = "09:00"} ;
  AfternoonThree = quantity "15" ** {label = "15:00"} ;
  ClockQuestion = clockQuestion ;
  ClockQuestionAnswers = clockQuestion ;
  ClockLabel time = {s = time.label} ;
  ClockModel time = clockReply (mkNP <lin Card time : Card> hour_N) ;
  ClockAnswers time = clockReply (mkNP <lin Card (time ** {s = variants {time.s ; time.digits}}) : Card> hour_N) ;
  ClockShort time = variants {mkUtt (mkNP <lin Card (time ** {s = variants {time.s ; time.digits}}) : Card> hour_N) ; {s = time.label}} ;
  CloseBy = neuterPointing this_Quant ;
  OverThere = neuterPointing that_Quant ;
  IdentificationModel pointing item = identify positivePol pointing item ;
  IdentificationAnswers pointing item = variants {identify positivePol pointing item ; identify positivePol (neutralPointing) item} ;
  IdentificationNegative pointing item = variants {identify negativePol pointing item ; identify negativePol (neutralPointing) item} ;
  IdentificationShort item = mkUtt (mkNP a_Det item) ;
  ItemName item = mkUtt (mkNP a_Det item) ;
  OneEuro = quantity "1" ;
  TwoEuros = quantity "2" ;
  FiveEuros = quantity "5" ;
  TenEuros = quantity "10" ;
  PriceQuestion count item = priceQuestion (mkNP <lin Card count : Card> item) ;
  PriceQuestionAnswers count item = priceQuestion (mkNP <lin Card (count ** {s = variants {count.s ; count.digits}}) : Card> item) ;
  PriceModel count item amount = priceReply (mkNP <lin Card count : Card> item) (mkNP <lin Card amount : Card> euro_N) ;
  PriceAnswers count item amount = priceReply (mkNP <lin Card (count ** {s = variants {count.s ; count.digits}}) : Card> item) (mkNP <lin Card (amount ** {s = variants {amount.s ; amount.digits}}) : Card> euro_N) ;
  PriceShort amount = mkUtt (mkNP <lin Card (amount ** {s = variants {amount.s ; amount.digits}}) : Card> euro_N) ;
  One = quantity "1" ;
  Two = quantity "2" ;
  Three = quantity "3" ;
  Apple = mkCN L.apple_N ;
  TravelTicket = mkCN (P.mkN "jízdenka" "jízdenky" P.feminine) ;
  QuantityName count item = mkUtt (mkNP <lin Card count : Card> item) ;
  QuantityRequest count item = quantityRequest (mkNP <lin Card count : Card> item) ;
  QuantityAnswers count item = let np : NP = mkNP <lin Card (count ** {s = variants {count.s ; count.digits}}) : Card> item in variants {quantityRequest np ; E.UttAccNP np} ;
  DestinationModel place = destination (E.ProDrop i_Pron) positivePol place.to ;
  DestinationAnswers place = variants {destination (E.ProDrop i_Pron) positivePol place.to ; destination i_Pron positivePol place.to} ;
  DestinationNegative place = destination (E.ProDrop i_Pron) negativePol place.to ;
  DestinationShort place = mkUtt place.to ;
  SpeakerAtPlace place = mkUtt (mkS (mkCl (mkNP (E.ProDrop i_Pron)) place.at)) ;
  Bus = transportForms (P.hradN "autobus") ;
  Train = transportForms (P.mkN "vlak" "vlaku" P.mascInanimate) ;
  TransportQuestion = transportQuestion youPol_Pron ;
  TransportQuestionAnswers = variants {transportQuestion youPol_Pron ; transportQuestion youSg_Pron} ;
  TransportModel mode = transport (E.ProDrop i_Pron) positivePol mode.manner ;
  TransportAnswers mode = variants {transport (E.ProDrop i_Pron) positivePol mode.manner ; transport i_Pron positivePol mode.manner} ;
  TransportNegative mode = transport (E.ProDrop i_Pron) negativePol mode.manner ;
  TransportShort mode = mkUtt mode.manner ;
  Station = placeForms (mkNP (mkCN (P.mkA "vlakový") (P.mkN "nádraží" "nádraží" P.neuter))) on_Prep (P.mkPrep "na" P.accusative) ;
  Hotel = placeForms (mkNP (P.mkN "hotel" "hotelu" P.mascInanimate)) in_Prep to_Prep ;
  Toilet = placeForms (mkNP aPl_Det (P.mkN "toaleta" "toalety" P.feminine)) on_Prep (P.mkPrep "na" P.accusative) ;
  Near place = mkAdv (P.mkPrep "poblíž" P.genitive) place.name ;
  Here = P.mkAdv "tady" ;
  LocationQuestion place = mkUtt (mkQS (mkQCl where_IAdv place.name)) ;
  LocationModel place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationAnswers place location = mkUtt (mkS (mkCl place.name location)) ;
  LocationNegative place location = mkUtt (mkS negativePol (mkCl place.name location)) ;
  LocationShort location = mkUtt location ;
  Water = mkCN L.water_N ;
  Tea = mkCN (P.mkN "čaj" "čaje" P.mascInanimate) ;
  Coffee = mkCN (P.mkN "káva" "kávy" P.feminine) ;
  Glass drink = portion (P.mkN "sklenice" "sklenice" P.feminine) drink ;
  Cup drink = portion (P.mkN "šálek" "šálku" P.mascInanimate) drink ;
  ServingName serving = mkUtt serving ;
  Request serving = (mkPhr (E.UttAccNP serving) please_Voc) ;
  BriefRequest serving = E.UttAccNP serving ;
  AvailabilityQuestion drink = mkUtt (mkQS (mkCl (mkNP (E.ProDrop youPol_Pron)) have_V2 (mkNP drink))) ;
  AvailableReply drink = mkUtt (mkS (mkCl (mkNP (E.ProDrop we_Pron)) have_V2 (mkNP drink))) ;
  UnavailableReply drink = mkUtt (mkS negativePol (mkCl (mkNP (E.ProDrop we_Pron)) have_V2 (mkNP drink))) ;
  AvailableShort = yes_Utt ;
  UnavailableShort = no_Utt ;
  Like drink = preference positivePol drink ;
  DoNotLike drink = preference negativePol drink ;
  PreferenceModel p = p.model ;
  PreferenceAnswers p = p.answers ;
  RequestBill = mkPhr (E.UttAccNP bill) please_Voc ;
  BriefBill = E.UttAccNP bill ;
  Lina = mkNP (P.mkPN (P.mkN "Lina" "Liny" P.feminine)) ;
  Omar = mkNP (P.mkPN (P.mkN "Omar" "Omara" P.mascAnimate)) ;
  NameQuestion = nameQuestion youPol_Pron ;
  NameQuestionAnswers = variants {nameQuestion youPol_Pron ; nameQuestion youSg_Pron} ;
  -- jmenovat se takes a predicative name in the nominative, not an accusative patient.
  NameReply name = nameReply name ;
  NameReplyAnswers name = variants {nameReply name ; mkUtt (mkS (mkCl (mkNP i_Pron) name)) ;
    mkUtt (mkS (mkCl (mkNP (E.ProDrop i_Pron)) name))} ;
  NameLabel name = mkUtt name ;
  RepeatSpeech = mkVP (P.mkV2 (P.kupovatV "zopakovat")) neutralPointing ;
  SlowerSpeech = mkVP (mkVP speak_V) (P.mkAdv "pomaleji") ;
  RepairModel action = repair action ;
  RepairAnswers action = variants {repair action ; mkPhr (mkUtt (mkImp action)) please_Voc ; mkUtt politeImpForm (mkImp action) ; mkUtt (mkImp action)} ;
  FinnishLanguage = language (P.mkN "finština" "finštiny" P.feminine) "finsky" ;
  GermanLanguage = language (P.mkN "němčina" "němčiny" P.feminine) "německy" ;
  EnglishLanguage = language (P.mkN "angličtina" "angličtiny" P.feminine) "anglicky" ;
  LanguagesQuestion = languagesQuestion youPol_Pron ;
  LanguagesQuestionAnswers = variants {languagesQuestion youPol_Pron ; languagesQuestion youSg_Pron} ;
  LanguageModel language = languageReply (E.ProDrop i_Pron) positivePol language.spoken ;
  LanguageAnswers language = variants {languageReply (E.ProDrop i_Pron) positivePol language.spoken ;
    languageReply i_Pron positivePol language.spoken ;
    languageReply (E.ProDrop i_Pron) positivePol (mkAdv (P.mkPrep P.instrumental) language.name)} ;
  LanguageShort language = variants {mkUtt language.spoken ; mkUtt (mkAdv (P.mkPrep P.instrumental) language.name)} ;
  LanguageNegative language = languageReply (E.ProDrop i_Pron) negativePol language.spoken ;
  Student = {model = mkCN (P.mkA "vysokoškolský") (P.mkN "student" "studenta" P.mascAnimate) ; answers = variants {mkCN (P.mkA "vysokoškolský") (P.mkN "student" "studenta" P.mascAnimate) ; mkCN (P.mkA "vysokoškolský") (P.mkN "studentka" "studentky" P.feminine)}} ;
  Teacher = {model = mkCN (P.mkN "učitel" "učitele" P.mascAnimate) ; answers = variants {mkCN (P.mkN "učitel" "učitele" P.mascAnimate) ; mkCN (P.mkN "učitelka" "učitelky" P.feminine)}} ;
  RoleQuestion = roleQuestion youPol_Pron ;
  RoleQuestionAnswers = variants {roleQuestion youPol_Pron ; roleQuestion youSg_Pron} ;
  RoleModel role = roleReply (E.ProDrop i_Pron) positivePol role.model ;
  RoleAnswers role = variants {roleReply (E.ProDrop i_Pron) positivePol role.answers ; roleReply i_Pron positivePol role.answers} ;
  RoleShort role = mkUtt (mkNP role.answers) ;
  RoleNegative role = roleReply (E.ProDrop i_Pron) negativePol role.answers ;
  Reading = mkNP (P.mkN "čtení" "čtení" P.neuter) ;
  Walking = mkNP aPl_Det (P.mkN "procházka" "procházky" P.feminine) ;
  InterestQuestion = interestQuestion youPol_Pron ;
  InterestQuestionAnswers = variants {interestQuestion youPol_Pron ; interestQuestion youSg_Pron} ;
  InterestModel activity = interestReply i_Pron positivePol activity ;
  InterestAnswers activity = interestReply i_Pron positivePol activity ;
  InterestShort activity = mkUtt activity ;
  InterestNegative activity = interestReply i_Pron negativePol activity ;
  Finland = mkNP (P.mkPN (P.mkN "Finsko" "Finska" P.neuter)) ;
  Germany = mkNP (P.mkPN (P.mkN "Německo" "Německa" P.neuter)) ;
  -- Helsinky is a plural-only name in Czech.
  Helsinki = mkNP thePl_Det (lin N {
    snom,sgen,sdat,sacc,svoc,sloc,sins = nonExist ;
    pnom,pacc = "Helsinky" ; pgen = "Helsinek" ; pdat = "Helsinkám" ;
    ploc = "Helsinkách" ; pins = "Helsinkami" ; g,gPl = P.feminine
    }) ;
  Berlin = mkNP (P.mkPN ((P.hradN "Berlín") ** {sgen = "Berlína" ; sloc = "Berlíně"})) ;
  OriginQuestion = originQuestion youPol_Pron ;
  OriginQuestionAnswers = variants {originQuestion youPol_Pron ; originQuestion youSg_Pron} ;
  ResidenceQuestion = residenceQuestion youPol_Pron ;
  ResidenceQuestionAnswers = variants {residenceQuestion youPol_Pron ; residenceQuestion youSg_Pron} ;
  OriginModel country = originReply (E.ProDrop i_Pron) country ;
  OriginAnswers country = variants {originReply (E.ProDrop i_Pron) country ; originReply i_Pron country} ;
  ResidenceModel city = residenceReply (E.ProDrop i_Pron) in_Prep city ;
  ResidenceAnswers city = variants {residenceReply (E.ProDrop i_Pron) in_Prep city ; residenceReply i_Pron in_Prep city} ;
  OriginShort country = mkUtt (mkAdv from_Prep country) ;
  ResidenceShort city = mkUtt (mkAdv in_Prep city) ;
  CountryResidence country = residenceReply (E.ProDrop i_Pron) in_Prep country ;
  CityOrigin city = originReply (E.ProDrop i_Pron) city ;
oper
  TransportForms : Type = {name : NP ; manner : Adv} ;
  transportForms : N -> TransportForms = \noun -> {
    name = mkNP noun ;
    manner = mkAdv (P.mkPrep P.instrumental) (mkNP noun)
    } ;
  roomFor : Card -> NP = \n -> mkNP (mkNP (mkCard "1") (P.strojN "pokoj")) (mkAdv (P.mkPrep "na" P.accusative) (mkNP n (night_N))) ;
  night_N : N = (P.kostN "noc") ** {pdat = "nocím" ; ploc = "nocích" ; pins = "nocemi"} ;
  help_V2 : V2 = P.mkV2 (P.mkV "pomoci" "pomohu" "pomůžeš" "pomůže" "pomůžeme" "pomůžete" "pomohou" "pomohl" "pomohli" "pomoz" "pomozme" "pomozte") P.dative ;
  helpQuestion : Pron -> Pron -> Utt = \helper,recipient ->
    mkUtt (mkQS (mkQCl (mkCl (mkNP (E.ProDrop helper)) can_VV (mkVP help_V2 (mkNP recipient))))) ;
  weekday : N -> Adv ** {label : Str} = \n ->
    (mkAdv (P.v_Prep P.accusative) (mkNP n)) ** {label = (mkUtt (mkNP n)).s} ;
  day_N : N = (P.hradN "den") ** {
    sgen = "dne" ; sdat,svoc,sloc = "dni" ; sins = "dnem" ;
    pnom,pacc,pins = "dny" ; pgen = "dnů" ; pdat = "dnům" ; ploc = "dnech"
    } ;
  meetingSpeaker : Pron = E.ProDrop we_Pron ;
  meetingVP : VP = mkVP (P.seV (P.mkV "sejít" "sejdu" "sejdeš" "sejde" "sejdeme" "sejdete" "sejdou" "sešel" "sešli" "sejdi" "sejděme" "sejděte")) ;
  meetingQuestion : IAdv -> Utt = \question -> mkUtt (mkQS (mkQCl question (mkCl (mkNP meetingSpeaker) meetingVP))) ;
  meetingAt : Card -> Adv = \n -> mkAdv (P.v_Prep P.accusative) (mkNP n hour_N) ;
  meetingAnswers : Adv -> Utt = \detail -> variants {meeting positivePol detail ;
    mkUtt (mkS (mkCl (mkNP (we_Pron)) (mkVP meetingVP detail)))} ;
  meeting : Pol -> Adv -> Utt = \pol,detail ->
    mkUtt (mkS pol (mkCl (mkNP meetingSpeaker) (mkVP meetingVP detail))) ;
  hour_N : N = P.zenaN "hodina" ;
  clockQuestion : Utt = mkUtt (mkQS (mkQCl (mkIP how8many_IDet hour_N) (P.mkAdv "teď"))) ;
  clockReply : NP -> Utt = \np -> mkUtt (mkS (mkCl (mkVP np))) ;
  -- Neutral demonstrative to has the RGL ten/to inflection, without -to.
  neutralPointing : NP = neuterPointing (lin Quant (R.demPronFormsAdjective (R.mkDemPronForms "t") "")) ;
  neuterPointing : Quant -> NP = \quant ->
    let det : Det = mkDet quant ;
        forms : R.Case => Str = \\c => det.s ! R.Neutr ! c
    in lin NP (R.npForms forms forms ** {
      clit = forms ; a = R.numeralAgr R.Neutr det R.P3 ; m = R.numeralModAgr R.Neutr det ;
      hasClit = False ; isDrop = False ; isPron = False
      }) ;
  identify : Pol -> NP -> CN -> Utt = \pol,pointing,item ->
    mkUtt (mkS pol (mkCl pointing (mkNP a_Det item))) ;
  -- Adapted from gf-contrib phrasebook Words*.gf: cost takes an amount.
  cost_V : V = (P.mkV "stát" "stojím" "stojíš" "stojí" "stojíme" "stojíte" "stojí" "stál" "stáli" "stůj" "stůjme" "stůjte") ;
  euro_N : N = ((P.mestoN "euro") ** {pgen = "eur"}) ;
  priceQuestion : NP -> Utt = \items -> mkUtt (mkQS (mkQCl how8much_IAdv (mkCl items cost_V))) ;
  priceReply : NP -> NP -> Utt = \items,amount -> mkUtt (mkS (mkCl items (P.mkV2 cost_V) amount)) ;
  -- Word and digit spellings share agreement, but both retain their own
  -- inflection table so parsing can recover the count from its surface.
  CountForms : Type = Card ** {digits : R.Gender => R.Case => Str} ;
  quantity : Str -> CountForms = \n ->
    let spoken : Card = mkCard n ; written : Card = mkCard (mkDigits n)
    in spoken ** {digits = written.s} ;
  quantityRequest : NP -> {s : Str} = \np -> mkPhr (E.UttAccNP np) please_Voc ;
  -- Resolve lexical case government before Place becomes a grammar category;
  -- carrying both Prep parameters multiplies its runtime categories needlessly.
  PlaceForms : Type = {name : NP ; at,to : Adv} ;
  placeForms : NP -> Prep -> Prep -> PlaceForms = \name,at,to ->
    {name = name ; at = mkAdv at name ; to = mkAdv to name} ;
  -- Directional chtít is a complete goal statement without choosing jít
  -- (on foot) or jet (by vehicle).
  destination : Pron -> Pol -> Adv -> Utt = \speaker,pol,goal ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (G.UseV want_VV) goal))) ;
  travel_V : V = P.kupovatV "cestovat" ;
  transportQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP (E.ProDrop speaker)) travel_V))) ;
  transport : Pron -> Pol -> Adv -> Utt = \speaker,pol,mode ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP travel_V) mode))) ;
  roleQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl whatSg_IP (mkNP (E.ProDrop speaker)) (do_V2))) ;
  roleReply : Pron -> Pol -> CN -> Utt = \speaker,pol,role ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkNP role))) ;
  interestQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl whatSg_IP (mkVP enjoy_V2 (mkNP speaker)))) ;
  interestReply : Pron -> Pol -> NP -> Utt = \speaker,pol,activity ->
    mkUtt (mkS pol (mkCl activity enjoy_V2 (mkNP speaker))) ;
  do_V2 : V2 = P.mkV2 (P.mkV "dělat" "dělám" "děláš" "dělá" "děláme" "děláte" "dělají" "dělal" "dělali" "dělej" "dělejme" "dělejte") ;
  enjoy_V2 : V2 = P.mkV2 (P.mkV "bavit" "bavím" "bavíš" "baví" "bavíme" "bavíte" "baví" "bavil" "bavili" "bav" "bavme" "bavte") ;
  -- Noun/adverb distinction adapted from gf-contrib phrasebook at 35b4595.
  -- The language's citation noun and spoken adverb are distinct lexical forms.
  language : N -> Str -> {name : NP ; spoken : Adv} = \name,spoken -> {name = mkNP name ; spoken = P.mkAdv spoken} ;
  languagesQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIP which_IQuant pluralNum (mkCN (P.mkN "jazyk" "jazyka" P.mascInanimate)))
      (mkNP (E.ProDrop speaker)) (P.mkV2 speak_V P.instrumental))) ;
  languageReply : Pron -> Pol -> Adv -> Utt = \speaker,pol,spoken ->
    mkUtt (mkS pol (mkCl (mkNP speaker) (mkVP (mkVP speak_V) spoken))) ;
  originQuestion : Pron -> Utt = \speaker -> mkUtt (mkQS (mkQCl (mkIAdv from_Prep (mkIP which_IDet (P.mkN "země" "země" P.feminine))) (mkNP (E.ProDrop speaker)))) ;
  residenceQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl (mkIAdv in_Prep (mkIP which_IDet L.city_N))
      (mkCl (mkNP (E.ProDrop speaker)) reside_V))) ;
  originReply : Pron -> NP -> Utt = \speaker,place -> mkUtt (mkS (mkCl (mkNP speaker) (mkAdv from_Prep place))) ;
  residenceReply : Pron -> Prep -> NP -> Utt = \speaker,prep,place ->
    mkUtt (mkS (mkCl (mkNP speaker) (P.mkV2 reside_V prep) place)) ;
  reside_V : V = P.mkV "bydlet" "bydlím" "bydlíš" "bydlí" "bydlíme" "bydlíte" "bydlí" "bydlel" "bydleli" "bydli" "bydleme" "bydlete" ;
  nameReply : NP -> Utt = \name -> mkUtt (mkS (mkCl (mkNP (E.ProDrop i_Pron)) (P.mkV2 name_V P.nominative) name)) ;
  -- Naming and speech paradigms adapted from gf-contrib 35b4595, WordsCze.gf.
  name_V : V = P.reflV (P.kupovatV "jmenovat") P.accusative ;
  speak_V : V = P.mkV "mluvit" "mluvím" "mluvíš" "mluví" "mluvíme" "mluvíte" "mluví" "mluvil" "mluvili" "mluv" "mluvme" "mluvte" ;
  nameQuestion : Pron -> Utt = \speaker ->
    mkUtt (mkQS (mkQCl how_IAdv (mkCl (mkNP (E.ProDrop speaker)) name_V))) ;
  repair : VP -> {s : Str} = \action -> mkPhr (mkUtt politeImpForm (mkImp action)) please_Voc ;
  -- Adapted from gf-contrib 35b4595, phrasebook/WordsCze.gf (ALike).
  -- The model selects the masculine form explicitly; the objective accepts
  -- either speaker agreement form, independently of the learner's identity.
  preference : Pol -> CN -> {model, answers : Utt} = \pol,drink ->
    let masculine : Utt = preferenceUtt pol (E.ProDrop i_Pron) drink ;
        feminine : Utt = preferenceUtt pol (E.ProDrop E.iFem_Pron) drink
    in {model = masculine ; answers = variants {masculine ; feminine ;
         preferenceUtt pol i_Pron drink ; preferenceUtt pol E.iFem_Pron drink}} ;
  preferenceUtt : Pol -> Pron -> CN -> Utt = \pol,speaker,drink ->
    mkUtt (mkS pol (mkCl (mkNP speaker)
      (mkVP (X.SlashV2AP have_V2 (P.shortAP "rád" "ráda" "rádo" "rádi" "rády" "ráda")) (mkNP drink)))) ;
  bill : NP = mkNP (P.mkN "účet" "účtu" P.mascInanimate) ;
  portion : N -> CN -> NP = \container,drink -> mkNP a_Det (mkCN (mkCN container) (mkAdv (P.mkPrep P.genitive) (mkNP drink))) ;
}
