concrete PalaverCourseCze of PalaverCourse = open
  SyntaxCze,
  (P = ParadigmsCze),
  (R = ResCze),
  Prelude
in {
flags coding=utf8 ;

param
  RelationKind = InsideDestination | InsideStatic | InsideSource |
    OutsideDestination | OutsideStatic | OutsideSource ;

oper
  NounLex : Type = {
    rgl : SyntaxCze.N ;
    toward : Str ;
    outsideDestination : SyntaxCze.Prep ;
    vocative : Str ;
    dative : Str ;
    exterior : Str
    } ;

  nounLex : SyntaxCze.N -> NounLex = \noun -> {
    rgl = noun ; toward = "k" ; outsideDestination = P.mkPrep "na" P.accusative ;
    vocative = noun.svoc ; dative = noun.sdat ; exterior = "na" ++ noun.sacc
    } ;

  destinationNoun : Str -> SyntaxCze.Prep -> SyntaxCze.N -> NounLex = \toward,prep,noun -> {
    rgl = noun ; toward = toward ; outsideDestination = prep ;
    vocative = noun.svoc ; dative = noun.sdat ; exterior = prep.s ++ noun.sacc
    } ;

  addressedNoun : Str -> NounLex -> NounLex = \vocative,noun -> noun ** {vocative = vocative} ;
  dativeNoun : Str -> NounLex -> NounLex = \dative,noun -> noun ** {dative = dative} ;
  exteriorNoun : Str -> NounLex -> NounLex = \exterior,noun -> noun ** {exterior = exterior} ;

  VerbLex : Type = {
    inf : Str ;
    pres : R.Agr => Str ;
    past : R.Agr => Str ;
    imp : Str
    } ;

  VerbPhrase : Type = {
    pres : R.Agr => Str ;
    past : R.Agr => Str ;
    inf : Str ;
    imp : Str
    } ;

  mkVerb :
    (inf,sg1,sg2,sg3,pl1,pl2,pl3,
     pastM,pastF,pastN,pastAnimPl,pastOtherPl,imp : Str) -> VerbLex =
    \inf,sg1,sg2,sg3,pl1,pl2,pl3,pastM,pastF,pastN,pastAnimPl,pastOtherPl,imp -> {
      inf = inf ;
      pres = table {
        R.Ag _ R.Sg R.P1 => sg1 ;
        R.Ag _ R.Sg R.P2 => sg2 ;
        R.Ag _ R.Sg R.P3 | R.AgQuant _ => sg3 ;
        R.Ag _ R.Pl R.P1 => pl1 ;
        R.Ag _ R.Pl R.P2 | R.AgPol _ => pl2 ;
        R.Ag _ R.Pl R.P3 => pl3
        } ;
      past = table {
        R.Ag (R.Masc R.Anim) R.Sg _ | R.AgPol (R.Masc R.Anim) => pastM ;
        R.Ag (R.Masc R.Inanim) R.Sg _ | R.AgPol (R.Masc R.Inanim) => pastM ;
        R.Ag R.Fem R.Sg _ | R.AgPol R.Fem => pastF ;
        R.Ag R.Neutr R.Sg _ | R.AgPol R.Neutr | R.AgQuant _ => pastN ;
        R.Ag (R.Masc R.Anim) R.Pl _ => pastAnimPl ;
        R.Ag R.Neutr R.Pl _ => pastF ;
        R.Ag _ R.Pl _ => pastOtherPl
        } ;
      imp = imp
      } ;

  bareVP : VerbLex -> VerbPhrase = \verb -> {
    pres = verb.pres ; past = verb.past ; inf = verb.inf ; imp = verb.imp
    } ;

  appendVP : VerbPhrase -> Str -> VerbPhrase = \verbPhrase,complement -> {
    pres = \\agr => verbPhrase.pres ! agr ++ complement ;
    past = \\agr => verbPhrase.past ! agr ++ complement ;
    inf = verbPhrase.inf ++ complement ;
    imp = verbPhrase.imp ++ complement
    } ;

  -- The story composes already selected nominal case forms, never RGL nominal
  -- modifiers. Project at the RGL boundary to avoid carrying unused modifier,
  -- agreement and pronoun parameters through multi-argument story rules.
  NounPhrase : Type = {s,prep,clit : R.Case => Str ; hasClit : Bool} ;
  nounPhrase : SyntaxCze.NP -> NounPhrase = \np -> {
    s = np.s ; prep = np.prep ; clit = np.clit ; hasClit = np.hasClit
    } ;
  -- Past-tense agreement for "X and Y": any masculine animate noun gives -i
  -- (kohout a slepice šli); two neuter plurals give -a; everything else,
  -- including two neuter singulars, gives -y (slepice a slepice šly).
  -- Fem stands in for the -y form.
  coordinateGender : R.Agr -> R.Agr -> R.Gender = \left,right -> case <left,right> of {
    <R.Ag (R.Masc R.Anim) _ _,_> | <_,R.Ag (R.Masc R.Anim) _ _> => R.Masc R.Anim ;
    <R.Ag R.Neutr R.Pl _, R.Ag R.Neutr R.Pl _> => R.Neutr ;
    _ => R.Fem
    } ;
  coordinateNP : SyntaxCze.Conj -> NounPhrase -> NounPhrase -> NounPhrase = \conj,left,right -> {
    s = \\c => conj.s1 ++ left.s ! c ++ conj.s2 ++ right.s ! c ;
    prep = \\c => conj.s1 ++ left.prep ! c ++ conj.s2 ++ right.prep ! c ;
    clit = \\c => conj.s1 ++ left.s ! c ++ conj.s2 ++ right.s ! c ;
    hasClit = False
    } ;
  prepNP : SyntaxCze.Prep -> NounPhrase -> SyntaxCze.Adv = \prep,np ->
    lin Adv {s = R.fullComplement prep np.s np.prep} ;
  npForm : NounPhrase -> R.Case -> Str = \nounPhrase,case_ ->
    case nounPhrase.hasClit of {
      True => nounPhrase.clit ! case_ ;
      False => nounPhrase.s ! case_
      } ;

  nounNP : NounLex -> NounPhrase = \noun -> nounPhrase (mkNP noun.rgl) ;
  adjectiveSgNom : SyntaxCze.A -> R.Gender -> Str = \adjective,gender ->
    case gender of {
      R.Masc _ => adjective.msnom ;
      R.Fem => adjective.fsnom ;
      R.Neutr => adjective.nsnom
      } ;
  vocativePhrase : SyntaxCze.A -> NounLex -> Str = \adjective,noun ->
    adjectiveSgNom adjective noun.rgl.g ++ noun.vocative ;
  -- These application sentences are already realized; they are never passed to
  -- RGL clause operations, which require separate clitic and body fields.
  sentence : Str -> {s : Str} = \text -> {s = text} ;
  utterance : Str -> SyntaxCze.Utt = \text -> lin Utt {s = text} ;
  punctuate : Str -> Str -> SyntaxCze.Utt = \text,mark ->
    utterance (CAPIT ++ text ++ SOFT_BIND ++ mark) ;

  goVerb : VerbLex = mkVerb "jít" "jdu" "jdeš" "jde" "jdeme" "jdete" "jdou"
    "šel" "šla" "šlo" "šli" "šly" "jdi" ;
  beVerb : VerbLex = mkVerb "být" "jsem" "jsi" "je" "jsme" "jste" "jsou"
    "byl" "byla" "bylo" "byli" "byly" "buď" ;
  commandVerb : VerbLex = mkVerb "přikázat" "přikážu" "přikážeš" "přikáže" "přikážeme" "přikážete" "přikážou"
    "přikázal" "přikázala" "přikázalo" "přikázali" "přikázaly" "přikaž" ;
  fetchVerb : VerbLex = mkVerb "přinést" "přinesu" "přineseš" "přinese" "přineseme" "přinesete" "přinesou"
    "přinesl" "přinesla" "přineslo" "přinesli" "přinesly" "přines" ;
  makeVerb : VerbLex = mkVerb "udělat" "udělám" "uděláš" "udělá" "uděláme" "uděláte" "udělají"
    "udělal" "udělala" "udělalo" "udělali" "udělaly" "udělej" ;
  climbVerb : VerbLex = mkVerb "vylézt" "vylezu" "vylezeš" "vyleze" "vylezeme" "vylezete" "vylezou"
    "vylezl" "vylezla" "vylezlo" "vylezli" "vylezly" "vylez" ;
  sayVerb : VerbLex = mkVerb "říct" "řeknu" "řekneš" "řekne" "řekneme" "řeknete" "řeknou"
    "řekl" "řekla" "řeklo" "řekli" "řekly" "řekni" ;
  giveVerb : VerbLex = mkVerb "dát" "dám" "dáš" "dá" "dáme" "dáte" "dají"
    "dal" "dala" "dalo" "dali" "daly" "dej" ;
  bringVerb : VerbLex = mkVerb "přinést" "přinesu" "přineseš" "přinese" "přineseme" "přinesete" "přinesou"
    "přinesl" "přinesla" "přineslo" "přinesli" "přinesly" "přines" ;
  takeVerb : VerbLex = mkVerb "odnést" "odnesu" "odneseš" "odnese" "odneseme" "odnesete" "odnesou"
    "odnesl" "odnesla" "odneslo" "odnesli" "odnesly" "odnes" ;
  dieVerb : VerbLex = mkVerb "zemřít" "zemřu" "zemřeš" "zemře" "zemřeme" "zemřete" "zemřou"
    "zemřel" "zemřela" "zemřelo" "zemřeli" "zemřely" "zemři" ;
  knowVerb : VerbLex = mkVerb "vědět" "vím" "víš" "ví" "víme" "víte" "vědí"
    "věděl" "věděla" "vědělo" "věděli" "věděly" "věz" ;

lincat
  N = NounLex ;
  A = SyntaxCze.A ;
  S = {s : Str} ;
  NP = {
    rgl : NounPhrase ; agr : R.Agr ; toward : Str ;
    outsideDestination : SyntaxCze.Prep ; dative : Str ; exterior : Str
    } ;
  VP = VerbPhrase ;
  V = VerbLex ;
  Adv = SyntaxCze.Adv ;
  Conj = SyntaxCze.Conj ;
  SpatialRelation = {kind : RelationKind} ;
  Utt = SyntaxCze.Utt ;
  BasicPhrase = {s : Str} ;
  V2 = {verb : VerbLex ; objectCase : R.Case ; recipient : Str} ;
  V3 = {verb : VerbLex ; objectCase : R.Case ; recipientCase : R.Case} ;
  V2V = {verb : VerbLex ; addresseeCase : R.Case} ;
  VS = VerbLex ;
  Pron = {rgl : NounPhrase ; agr : R.Agr} ;
  Prep = {s : Str} ;
  Subj = {s : Str} ;
  ObjectCase = {case_ : R.Case} ;
  SubjectPerson = {agr : R.Agr} ;

lin
  IndefN_Utt noun = utterance (noun.rgl.snom) ;
  DefN_Utt noun = utterance (noun.rgl.snom) ;
  PredA_Utt noun adjective = utterance
    (noun.rgl.snom ++ "je" ++ adjectiveSgNom adjective noun.rgl.g) ;
  Sentence_Utt value = punctuate value.s "." ;
  IndefNP noun = {
    rgl = nounNP noun ; agr = R.Ag noun.rgl.g R.Sg R.P3 ;
    toward = noun.toward ; outsideDestination = noun.outsideDestination ;
    dative = noun.dative ; exterior = noun.exterior
    } ;
  DefNP noun = {
    rgl = nounNP noun ; agr = R.Ag noun.rgl.g R.Sg R.P3 ;
    toward = noun.toward ; outsideDestination = noun.outsideDestination ;
    dative = noun.dative ; exterior = noun.exterior
    } ;
  CoordNP conjunction left right = {
    rgl = coordinateNP conjunction left.rgl right.rgl ;
    agr = R.Ag (coordinateGender left.agr right.agr) R.Pl R.P3 ;
    toward = "k" ; outsideDestination = P.mkPrep "na" P.accusative ;
    dative = left.rgl.s ! R.Dat ++ conjunction.s2 ++ right.rgl.s ! R.Dat ;
    exterior = "k" ++ left.rgl.s ! R.Dat ++ conjunction.s2 ++ right.rgl.s ! R.Dat
    } ;
  UseV_VP verb = bareVP verb ;
  AdvVP verbPhrase adverb = appendVP verbPhrase adverb.s ;
  PastPosS subject verbPhrase = sentence
    (subject.rgl.s ! R.Nom ++ verbPhrase.past ! subject.agr) ;
  InitialAdvS adverb value = sentence (adverb.s ++ value.s) ;
  NegPastExistentialS adverb verb noun = sentence
    ("ne" ++ BIND ++ (verb.past ! R.Ag noun.rgl.g R.Sg R.P3) ++ adverb.s ++ noun.rgl.snom) ;
  Destination_Rel = {kind = InsideDestination} ;
  StaticLocation_Rel = {kind = InsideStatic} ;
  Source_Rel = {kind = InsideSource} ;
  SpatialNP_Adv relation nounPhrase = case relation.kind of {
    InsideDestination => prepNP (P.mkPrep "do" P.genitive) nounPhrase.rgl ;
    InsideStatic => prepNP (P.mkPrep "v" P.locative) nounPhrase.rgl ;
    InsideSource => prepNP (P.mkPrep "z" P.genitive) nounPhrase.rgl ;
    OutsideDestination => lin Adv {s = nounPhrase.exterior} ;
    OutsideStatic => prepNP (P.mkPrep "na" P.locative) nounPhrase.rgl ;
    OutsideSource => prepNP (P.mkPrep "z" P.genitive) nounPhrase.rgl
    } ;

  Greeting_Phrase = {s = "Dobrý den"} ;
  Leaving_Phrase = {s = "Na shledanou"} ;
  Gratitude_Phrase = {s = "Děkuji"} ;
  ThanksResponse_Phrase = {s = "Není zač"} ;
  PoliteAttention_Phrase = {s = "Promiňte"} ;
  Apology_Phrase = {s = "Omlouvám se"} ;
  Agreement_Phrase = {s = "Ano"} ;
  Disagreement_Phrase = {s = "Ne"} ;
  BasicPhrase_Utt phrase = utterance phrase.s ;

  fox_N = nounLex (P.mkN "liška" "lišky" P.feminine) ;
  dog_N = nounLex (P.mkN "pes" "psa" P.mascAnimate) ;
  cat_N = nounLex (P.mkN "kočka" "kočky" P.feminine) ;
  car_N = nounLex (P.mkN "auto" "auta" P.neuter) ;
  house_N = nounLex (P.mkN "dům" "domu" P.mascInanimate) ;
  book_N = nounLex (P.mkN "kniha" "knihy" P.feminine) ;
  apple_N = nounLex (P.mkN "jablko" "jablka" P.neuter) ;
  red_A = P.mkA "červený" ;
  cold_A = P.mkA "studený" ;
  once_Adv = P.mkAdv "jednou" ;
  rooster_N = destinationNoun "ke" (P.mkPrep "na" P.accusative)
    (P.mkN "kohout" "kohouta" P.mascAnimate) ;
  hen_N = nounLex (P.mkN "slepice" "slepice" P.feminine) ;
  go_V = goVerb ;
  sauna_N = nounLex (P.mkN "sauna" "sauny" P.feminine) ;
  there_Adv = P.mkAdv "tam" ;
  be_V = beVerb ;
  water_N = nounLex (P.mkN "voda" "vody" P.feminine) ;
  and_Conj = SyntaxCze.and_Conj ;
  but_Conj = P.mkConj "ale" ;
  command_V2V = {verb = commandVerb ; addresseeCase = R.Dat} ;
  fetch_V2 = {verb = fetchVerb ; objectCase = R.Acc ; recipient = []} ;
  self_Adv = P.mkAdv "sám" ;
  hit_V2 = {verb = makeVerb ; objectCase = R.Acc ; recipient = []} ;
  steam_N = nounLex (P.mkN "pára" "páry" P.feminine) ;
  rise_V = climbVerb ;
  bench_N = destinationNoun "k" (P.mkPrep "na" P.accusative)
    (P.mkN "lavice" "lavice" P.feminine) ;
  toPerson_Prep = {s = "k"} ;
  well_N = exteriorNoun "ke studni" (dativeNoun "studni"
    (destinationNoun "ke" (P.mkPrep "ke" P.dative)
      (P.mkN "studna" "studny" P.feminine))) ;
  say_V = sayVerb ;
  good_A = P.mkA "dobrý" ;
  dear_A = P.mkA "milý" ;
  beautiful_A = P.mkA "krásný" ;
  i_Pron = let np = mkNP SyntaxCze.i_Pron in {rgl = nounPhrase np ; agr = np.a} ;
  MentionedNP noun = DefNP noun ;
  UsePronNP pronoun = {
    rgl = pronoun.rgl ; agr = pronoun.agr ;
    toward = "k" ; outsideDestination = P.mkPrep "na" P.accusative ;
    dative = pronoun.rgl.prep ! R.Dat ; exterior = "k" ++ pronoun.rgl.prep ! R.Dat
    } ;
  give_V2 = {verb = giveVerb ; objectCase = R.Acc ; recipient = []} ;
  give_V3 = {verb = giveVerb ; objectCase = R.Acc ; recipientCase = R.Dat} ;
  bring_V2 = {verb = bringVerb ; objectCase = R.Acc ; recipient = "mi"} ;
  bring_V3 = {verb = bringVerb ; objectCase = R.Acc ; recipientCase = R.Dat} ;
  cup_N = nounLex (P.mkN "hrnek" "hrnku" P.mascInanimate) ;
  bog_N = nounLex (P.mkN "bažina" "bažiny" P.feminine) ;
  iron_N = nounLex (P.mkN "železo" "železa" P.neuter) ;
  smith_N = destinationNoun "ke" (P.mkPrep "na" P.accusative)
    (P.mkN "kovář" "kováře" P.mascAnimate) ;
  awl_N = nounLex (P.mkN "šídlo" "šídla" P.neuter) ;
  cobbler_N = dativeNoun "ševci" (addressedNoun "ševče"
    (destinationNoun "ke" (P.mkPrep "na" P.accusative)
      (P.mkN "švec" "ševce" P.mascAnimate))) ;
  shoe_N = nounLex (P.mkN "bota" "boty" P.feminine) ;
  hostess_N = nounLex (P.mkN "hospodyně" "hospodyně" P.feminine) ;
  take_V3 = {verb = takeVerb ; objectCase = R.Acc ; recipientCase = R.Dat} ;
  meanwhile_Adv = P.mkAdv "mezitím" ;
  die_V = dieVerb ;
  know_VS = knowVerb ;
  this_Pron = let np : SyntaxCze.NP = mkNP this_Quant in {rgl = nounPhrase np ; agr = np.a} ;
  if_Subj = {s = "když"} ;

  MassNP noun = {
    rgl = nounNP noun ; agr = R.Ag noun.rgl.g R.Sg R.P3 ;
    toward = noun.toward ; outsideDestination = noun.outsideDestination ;
    dative = noun.dative ; exterior = noun.exterior
    } ;
  IndefPluralNP noun = {
    rgl = nounPhrase (mkNP aPl_Det noun.rgl) ; agr = R.Ag noun.rgl.g R.Pl R.P3 ;
    toward = noun.toward ; outsideDestination = noun.outsideDestination ;
    dative = noun.rgl.pdat ; exterior = noun.outsideDestination.s ++ noun.rgl.pacc
    } ;
  DefPluralNP noun = {
    rgl = nounPhrase (mkNP thePl_Det noun.rgl) ; agr = R.Ag noun.rgl.g R.Pl R.P3 ;
    toward = noun.toward ; outsideDestination = noun.outsideDestination ;
    dative = noun.rgl.pdat ; exterior = noun.outsideDestination.s ++ noun.rgl.pacc
    } ;
  PrepNP_Adv _ nounPhrase = prepNP
    (P.mkPrep nounPhrase.toward P.dative)
    (nounPhrase.rgl ** {prep = table {
      R.Dat => nounPhrase.dative ; case_ => nounPhrase.rgl.prep ! case_
      }}) ;
  ComplV2_VP verb objectCase object = let objectText = npForm object.rgl objectCase.case_ in {
    pres = \\agr => verb.recipient ++ verb.verb.pres ! agr ++ objectText ;
    past = \\agr => verb.recipient ++ verb.verb.past ! agr ++ objectText ;
    inf = verb.verb.inf ++ verb.recipient ++ objectText ;
    imp = verb.verb.imp ++ verb.recipient ++ objectText
    } ;
  ComplV3_VP verb objectCase object recipient =
    let recipientText = npForm recipient.rgl verb.recipientCase ;
        objectText = npForm object.rgl objectCase.case_ in
    case recipient.rgl.hasClit of {
      True => {
        pres = \\agr => recipientText ++ verb.verb.pres ! agr ++ objectText ;
        past = \\agr => recipientText ++ verb.verb.past ! agr ++ objectText ;
        inf = verb.verb.inf ++ recipientText ++ objectText ;
        imp = verb.verb.imp ++ recipientText ++ objectText
        } ;
      False => appendVP (appendVP (bareVP verb.verb) recipientText) objectText
      } ;
  ComplTakeV3_VP verb objectCase object destination =
    appendVP
      (appendVP (bareVP verb.verb) (npForm object.rgl objectCase.case_))
      (destination.toward ++ destination.dative) ;
  ComplV2V_VP verb addressee embedded objectCase object =
    appendVP
      (appendVP (bareVP verb.verb) (npForm addressee.rgl verb.addresseeCase))
      (embedded.verb.inf ++ npForm object.rgl objectCase.case_) ;
  TransferToAddressee_VP verb = appendVP (bareVP verb.verb) "ti to" ;
  VerbInitialPastS subject verbPhrase = sentence
    (subject.rgl.s ! R.Nom ++ verbPhrase.past ! subject.agr) ;
  AnaphoricPastS subject verbPhrase = sentence (verbPhrase.past ! subject.agr) ;
  AnaphoricAdvPastS subject adverb verbPhrase = sentence
    (adverb.s ++ verbPhrase.past ! subject.agr) ;
  PresentProDropS person verbPhrase = sentence (verbPhrase.pres ! person.agr) ;
  ConditionalS condition conjunction consequence = sentence
    (condition.s ++ SOFT_BIND ++ "," ++ conjunction.s ++ consequence.s) ;
  CoordS conjunction left right = sentence (left.s ++ conjunction.s2 ++ right.s) ;
  CommaS left right = sentence (left.s ++ SOFT_BIND ++ "," ++ right.s) ;
  SemicolonS left right = sentence (left.s ++ SOFT_BIND ++ ";" ++ right.s) ;
  Exclamation_Utt value = punctuate value.s "!" ;
  Colon_Utt value = punctuate value.s ":" ;
  AddressImp_Utt adjective1 noun1 adjective2 noun2 verbPhrase = punctuate
    (vocativePhrase adjective1 noun1 ++ SOFT_BIND ++ "," ++
     vocativePhrase adjective2 noun2 ++ SOFT_BIND ++ "," ++
     verbPhrase.imp) "!" ;
  AddressImpPeriod_Utt adjective1 noun1 adjective2 noun2 verbPhrase = punctuate
    (vocativePhrase adjective1 noun1 ++ SOFT_BIND ++ "," ++
     vocativePhrase adjective2 noun2 ++ SOFT_BIND ++ "," ++
     verbPhrase.imp) "." ;
  KnowingPossessionPastS subject action possessor possessed = sentence
    (action.past ! subject.agr ++ SOFT_BIND ++ "," ++ "protože" ++ knowVerb.past ! subject.agr ++ SOFT_BIND ++ "," ++
     "že" ++ possessor.rgl.s ! R.Nom ++ R.verbAgr have_V2 possessor.agr positivePol.p ++ possessed.rgl.s ! R.Acc) ;
  PastPerfectResultS subject _ temporal location resultVerb = sentence
    (subject.rgl.s ! R.Nom ++ temporal.s ++ location.s ++ resultVerb.past ! subject.agr) ;
  But_Utt conjunction value = punctuate (conjunction.s2 ++ value.s) "." ;

  Partitive_Object = {case_ = R.Acc} ;
  Total_Object = {case_ = R.Acc} ;
  FirstSingular_Person = {agr = R.Ag (R.Masc R.Anim) R.Sg R.P1} ;
  SecondSingular_Person = {agr = R.Ag (R.Masc R.Anim) R.Sg R.P2} ;
  ThirdSingular_Person = {agr = R.Ag (R.Masc R.Anim) R.Sg R.P3} ;
  ExternalDestination_Rel = {kind = OutsideDestination} ;
  ExternalStaticLocation_Rel = {kind = OutsideStatic} ;
  ExternalSource_Rel = {kind = OutsideSource} ;

linref
  N = \noun -> noun.rgl.snom ;
  A = \adjective -> adjective.msnom ;
  V = \verb -> verb.inf ;
  Adv = \adverb -> adverb.s ;
  Conj = \conjunction -> conjunction.s2 ;
  Pron = \pronoun -> pronoun.rgl.s ! R.Nom ;
  V2 = \verb -> verb.verb.inf ;
  V3 = \verb -> verb.verb.inf ;
  V2V = \verb -> verb.verb.inf ;
  VS = \verb -> verb.inf ;
  Prep = \prep -> prep.s ;
  Subj = \subj -> subj.s ;
}
