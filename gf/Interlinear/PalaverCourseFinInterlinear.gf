concrete PalaverCourseFinInterlinear of PalaverCourse = open
  SyntaxFin,
  (P = ParadigmsFin),
  (L = LexiconFin),
  PalaverStoryFin,
  PalaverInterlinear,
  PalaverSegmentsFin,
  ResFin,
  StemFin,
  Prelude
in {
flags coding=utf8 ;

param
  StoryNumber = StorySg | StoryPl ;
  StoryNominalCase = StoryNom | StoryGen | StoryPart | StoryIll | StoryIness | StoryElat | StoryAll | StoryAdess | StoryAbl ;
  StoryClauseForm = StoryPastSg | StoryPastPl | StoryPresent1 | StoryPresent2 | StoryPresent3 | StoryImperative2 ;
  StoryObjectCase = StoryPartitive | StoryTotal ;
  StorySpatialRelation = StoryDestination | StoryStaticLocation | StorySource | StoryExternalDestination | StoryExternalStaticLocation | StoryExternalSource ;

oper
  pastForm : StoryNumber -> StoryClauseForm = \number -> case number of {StorySg => StoryPastSg ; StoryPl => StoryPastPl} ;
  predicateCells : (StoryClauseForm => {finite : Str ; rest : Str}) -> StoryClauseForm -> Str =
    \cells,form -> (cells ! form).finite ++ (cells ! form).rest ;
  rglAndConj : SyntaxFin.Conj = and_Conj ;

  plainN : SyntaxFin.N -> {rgl : SyntaxFin.N ; expr : Str ; morphemes : NForm => Str ; supported : Bool} =
    \noun -> {rgl = noun ; expr = [] ; morphemes = table {f => noun.s ! f} ; supported = False} ;
  storyN : NominalFamily -> SyntaxFin.N -> Str -> {rgl : SyntaxFin.N ; expr : Str ; morphemes : NForm => Str ; supported : Bool} =
    \family,noun,expr -> {rgl = noun ; expr = expr ; morphemes = table {f => nominalSegments family f (noun.s ! f)} ; supported = True} ;
  plainA : SyntaxFin.A -> {rgl : SyntaxFin.A ; expr : Str ; morphemes : Str ; supported : Bool} =
    \adjective -> {rgl = adjective ; expr = [] ; morphemes = [] ; supported = False} ;
  storyA : SyntaxFin.A -> Str -> {rgl : SyntaxFin.A ; expr : Str ; morphemes : Str ; supported : Bool} =
    \adjective,expr -> {rgl = adjective ; expr = expr ; morphemes = segmentZero (adjective.s ! Posit ! AN (NCase Sg Nom)) ; supported = True} ;
  storyAdv : SyntaxFin.Adv -> Str -> Str -> {rgl : SyntaxFin.Adv ; normalCells : Str ; initialCells : Str ; supported : Bool} =
    \adverb,expr,initialSurface -> {
      rgl = adverb ; normalCells = atomicLexicalCell adverb.s ilAdv expr [] [] ;
      initialCells = atomicLexicalCell initialSurface ilAdv expr [] [] ; supported = True
      } ;
  storyV : SyntaxFin.V -> Str -> {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} =
    \verb,expr -> {rgl = verb ; expr = expr ; morphemes = table {f => verbSegments verb f} ; supported = True} ;

  nominalForm : StoryNumber -> StoryNominalCase -> NForm = \number,nounCase -> case number of {
    StorySg => case nounCase of {
      StoryNom => NCase Sg Nom ; StoryGen => NCase Sg Gen ; StoryPart => NCase Sg Part ;
      StoryIll => NCase Sg Illat ; StoryIness => NCase Sg Iness ; StoryElat => NCase Sg Elat ;
      StoryAll => NCase Sg Allat ; StoryAdess => NCase Sg Adess ; StoryAbl => NCase Sg Ablat
      } ;
    StoryPl => case nounCase of {
      StoryNom => NCase Pl Nom ; StoryGen => NCase Pl Gen ; StoryPart => NCase Pl Part ;
      StoryIll => NCase Pl Illat ; StoryIness => NCase Pl Iness ; StoryElat => NCase Pl Elat ;
      StoryAll => NCase Pl Allat ; StoryAdess => NCase Pl Adess ; StoryAbl => NCase Pl Ablat
      }
    } ;
  nominalTag : StoryNumber -> StoryNominalCase -> Str = \number,nounCase -> case <number,nounCase> of {
    <StorySg,StoryNom> => "NOM.SG" ; <StorySg,StoryGen> => "GEN.SG" ; <StorySg,StoryPart> => "PART.SG" ;
    <StorySg,StoryIll> => "ILL.SG" ; <StorySg,StoryIness> => "INE.SG" ; <StorySg,StoryElat> => "ELA.SG" ;
    <StorySg,StoryAll> => "ALL.SG" ; <StorySg,StoryAdess> => "ADE.SG" ; <StorySg,StoryAbl> => "ABL.SG" ;
    <StoryPl,StoryNom> => "NOM.PL" ; <StoryPl,StoryGen> => "GEN.PL" ; <StoryPl,StoryPart> => "PART.PL" ;
    <StoryPl,StoryIll> => "ILL.PL" ; <StoryPl,StoryIness> => "INE.PL" ; <StoryPl,StoryElat> => "ELA.PL" ;
    <StoryPl,StoryAll> => "ALL.PL" ; <StoryPl,StoryAdess> => "ADE.PL" ; <StoryPl,StoryAbl> => "ABL.PL"
    } ;
  nounCell : {rgl : SyntaxFin.N ; expr : Str ; morphemes : NForm => Str ; supported : Bool} -> StoryNumber -> StoryNominalCase -> Str =
    \noun,number,nounCase ->
      let form = nominalForm number nounCase ; surface = noun.rgl.s ! form
      in segmentedLexicalCell surface (noun.morphemes ! form)
        ilN noun.expr [] (case <number,nounCase> of {
          <StoryPl,StoryNom> => tagGroup "NOM.PL" ;
          <StoryPl,_> => tagGroup "PL" ++ tagGroup (case nounCase of {
            StoryGen => "GEN" ; StoryPart => "PART" ; StoryIll => "ILL" ;
            StoryIness => "INE" ; StoryElat => "ELA" ; StoryAll => "ALL" ;
            StoryAdess => "ADE" ; StoryAbl => "ABL" ; StoryNom => "NOM"}) ;
          _ => tagGroup (nominalTag number nounCase)
          }) ;
  adjectiveCell : {rgl : SyntaxFin.A ; expr : Str ; morphemes : Str ; supported : Bool} -> Str =
    \adjective -> let surface = adjective.rgl.s ! Posit ! (AN (NCase Sg Nom))
    in segmentedLexicalCell surface adjective.morphemes
      ilA adjective.expr [] (tagGroup "NOM.SG") ;
  clauseForm : StoryClauseForm -> VForm = \form -> case form of {
    StoryPastSg => Impf Sg P3 ; StoryPastPl => Impf Pl P3 ;
    StoryPresent1 => Presn Sg P1 ; StoryPresent2 => Presn Sg P2 ;
    StoryPresent3 => Presn Sg P3 ; StoryImperative2 => Imper Sg
    } ;
  verbSegments : SyntaxFin.V -> VForm -> Str = \verb,form -> let surface = verb.s ! form in case form of {
    Impf Sg P3 => segmentTail 1 surface + "-Ø" ;
    Impf Pl P3 => segmentTail 1 (Predef.tk 3 surface) + "-" + Predef.dp 3 surface ;
    Imper Sg => segmentZero surface ;
    Presn Sg P3 => case verb.s ! Inf Inf1 of {
      "olla" | "tuoda" | "viedä" | "lyödä" => segmentZero surface ;
      _ => segmentTail 1 surface} ;
    Presn Sg _ => segmentTail 1 surface ;
    Inf Inf3Illat => segmentTail 4 surface ;
    Inf Inf2Instr => segmentTail 2 surface ;
    Inf InfPresPart => segmentTail 2 (init surface) + "-" + last surface ;
    PastPartAct (AN (NCase Sg Nom)) => segmentTail 3 surface ;
    _ => surface
    } ;
  verbTag : StoryClauseForm -> Str = \form -> case form of {
    StoryPastSg => "PST.3SG" ; StoryPastPl => "PST.3PL" ; StoryPresent1 => "PRS.1SG" ;
    StoryPresent2 => "PRS.2SG" ; StoryPresent3 => "PRS.3SG" ; StoryImperative2 => "IMP.2SG"
    } ;
  verbCell : {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} -> Str -> Str -> StoryClauseForm -> Str =
    \verb,root,expr,form ->
      segmentedLexicalCell (verb.rgl.s ! clauseForm form) (verb.morphemes ! clauseForm form) root expr [] (case form of {
          StoryPastSg => tagGroup "PST" ++ tagGroup "3SG" ;
          StoryPastPl => tagGroup "PST" ++ tagGroup "3PL" ;
          _ => tagGroup (verbTag form)}) ;
  nonfiniteCell : {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} -> VForm -> Str -> Str -> Str = \verb,form,root,expr ->
    segmentedLexicalCell (verb.rgl.s ! form) (verb.morphemes ! form) root expr []
      (case form of {
        Inf Inf3Illat => tagGroup "INF3.ILL" ;
        Inf Inf2Instr => tagGroup "INF2.INS" ;
        Inf InfPresPart => tagGroup "PRS.PTCP" ++ tagGroup "GEN.SG" ;
        _ => tagGroup "PST.PTCP"}) ;
  pronounCase : StoryNominalCase -> Case = \c -> case c of {
    StoryNom => Nom ; StoryGen => Gen ; StoryPart => Part ; StoryIll => Illat ; StoryIness => Iness ; StoryElat => Elat ;
    StoryAll => Allat ; StoryAdess => Adess ; StoryAbl => Ablat} ;
  storyPron : SyntaxFin.NP -> Str -> {rgl : SyntaxFin.NP ; expr : Str ; morphemes : StoryNominalCase => Str} =
    \pronoun,expr -> {rgl = pronoun ; expr = expr ; morphemes = table {c =>
      nominalSegments RegularNominal (nominalForm StorySg c) (pronoun.s ! NPCase (pronounCase c))}} ;
  objectCells : StoryObjectCase -> StoryClauseForm -> {
      rgl : SyntaxFin.NP ; number : StoryNumber ; cells : StoryNominalCase => Str ; supported : Bool
      } -> Str = \objectCase,form,object -> case objectCase of {
    StoryPartitive => object.cells ! StoryPart ;
    StoryTotal => case object.number of {
      StoryPl => object.cells ! StoryNom ;
      StorySg => case form of {StoryImperative2 => object.cells ! StoryNom ; _ => object.cells ! StoryGen}
      }
    } ;
  unsupportedUtt : Str -> {s : Str ; palaverInterlinear : Str} =
    \surface -> {s = surface ; palaverInterlinear = unsupportedEnvelope} ;
  supportedEnvelope : Bool -> Str -> Str = \supported,cells -> case supported of {
    True => cellsEnvelopeV3 cells ; False => unsupportedEnvelope
    } ;

lincat
  N = {rgl : SyntaxFin.N ; expr : Str ; morphemes : NForm => Str ; supported : Bool} ;
  A = {rgl : SyntaxFin.A ; expr : Str ; morphemes : Str ; supported : Bool} ;
  S = {rgl : SyntaxFin.S ; cells : Str ; supported : Bool} ;
  NP = {rgl : SyntaxFin.NP ; number : StoryNumber ; cells : StoryNominalCase => Str ; supported : Bool} ;
  VP = {rgl : SyntaxFin.VP ; cells : StoryClauseForm => {finite : Str ; rest : Str} ; supported : Bool} ;
  V = {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} ;
  V2 = {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} ;
  V3 = {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} ;
  V2V = {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} ;
  VS = {rgl : SyntaxFin.V ; expr : Str ; morphemes : VForm => Str ; supported : Bool} ;
  Adv = {rgl : SyntaxFin.Adv ; normalCells : Str ; initialCells : Str ; supported : Bool} ;
  Conj = {rgl : SyntaxFin.Conj ; cells : Str ; supported : Bool} ;
  Pron = {rgl : SyntaxFin.NP ; expr : Str ; morphemes : StoryNominalCase => Str} ;
  Prep = {rgl : SyntaxFin.Prep ; cells : Str ; supported : Bool} ;
  Subj = {rgl : SyntaxFin.Subj ; cells : Str ; supported : Bool} ;
  ObjectCase = {objectCase : StoryObjectCase} ;
  SubjectPerson = {agr : Agr ; form : StoryClauseForm} ;
  SpatialRelation = {prep : SyntaxFin.Prep ; relation : StorySpatialRelation} ;
  Utt = {s : Str ; palaverInterlinear : Str} ;
  BasicPhrase = {s : Str} ;

lin
  IndefN_Utt noun = unsupportedUtt (mkUtt (mkNP noun.rgl)).s ;
  DefN_Utt noun = unsupportedUtt (mkUtt (mkNP noun.rgl)).s ;
  PredA_Utt noun adjective = unsupportedUtt (mkUtt (mkS (mkCl (mkNP noun.rgl) adjective.rgl))).s ;
  Sentence_Utt sentence = {
    s = CAPIT ++ (mkUtt sentence.rgl).s ++ SOFT_BIND ++ "." ;
    palaverInterlinear = supportedEnvelope sentence.supported (sentence.cells ++ dotCell)
    } ;
  IndefNP noun = {rgl = mkNP noun.rgl ; number = StorySg ; cells = table {c => nounCell noun StorySg c} ; supported = noun.supported} ;
  DefNP noun = {rgl = mkNP noun.rgl ; number = StorySg ; cells = table {c => nounCell noun StorySg c} ; supported = noun.supported} ;
  MassNP noun = {rgl = mkNP noun.rgl ; number = StorySg ; cells = table {c => nounCell noun StorySg c} ; supported = noun.supported} ;
  IndefPluralNP noun = {rgl = mkNP aPl_Det noun.rgl ; number = StoryPl ; cells = table {c => nounCell noun StoryPl c} ; supported = noun.supported} ;
  DefPluralNP noun = {rgl = mkNP thePl_Det noun.rgl ; number = StoryPl ; cells = table {c => nounCell noun StoryPl c} ; supported = noun.supported} ;
  CoordNP conjunction left right = {
    rgl = mkNP conjunction.rgl left.rgl right.rgl ; number = StoryPl ;
    cells = table {c => left.cells ! c ++ conjunction.cells ++ right.cells ! c} ;
    supported = andB conjunction.supported (andB left.supported right.supported)
    } ;
  UseV_VP verb = {rgl = mkVP verb.rgl ; cells = table {f => {finite = verbCell verb ilV verb.expr f ; rest = []}} ; supported = verb.supported} ;
  AdvVP verbPhrase adverb = {
    rgl = mkVP verbPhrase.rgl adverb.rgl ; cells = table {f => {finite = (verbPhrase.cells ! f).finite ; rest = (verbPhrase.cells ! f).rest ++ adverb.normalCells}} ;
    supported = andB verbPhrase.supported adverb.supported
    } ;
  ComplV2_VP verb objectCase object = {
    rgl = mkVP (P.mkV2 verb.rgl (case objectCase.objectCase of {StoryPartitive => P.casePrep P.partitive ; StoryTotal => P.accusative})) object.rgl ;
    cells = table {f => {finite = verbCell verb ilV2Root verb.expr f ; rest = objectCells objectCase.objectCase f object}} ;
    supported = andB verb.supported object.supported
    } ;
  ComplV3_VP verb objectCase object recipient = {
    rgl = mkVP (P.mkV3 verb.rgl (P.casePrep P.allative) (case objectCase.objectCase of {StoryPartitive => P.casePrep P.partitive ; StoryTotal => P.accusative})) recipient.rgl object.rgl ;
    cells = table {f => {finite = verbCell verb ilV3 verb.expr f ; rest = recipient.cells ! StoryAll ++ objectCells objectCase.objectCase f object}} ;
    supported = andB verb.supported (andB object.supported recipient.supported)
    } ;
  ComplTakeV3_VP verb objectCase object destination = {
    rgl = mkVP (P.mkV3 verb.rgl (case objectCase.objectCase of {StoryPartitive => P.casePrep P.partitive ; StoryTotal => P.accusative}) (P.casePrep P.allative)) object.rgl destination.rgl ;
    cells = table {f => {finite = verbCell verb ilV3 verb.expr f ; rest = objectCells objectCase.objectCase f object ++ destination.cells ! StoryAll}} ;
    supported = andB verb.supported (andB object.supported destination.supported)
    } ;
  ComplV2V_VP verb addressee embedded objectCase object = {
    rgl = mkVP (P.mkV2V verb.rgl (P.casePrep P.genitive)) addressee.rgl
      (mkVP (P.mkV2 embedded.rgl (case objectCase.objectCase of {StoryPartitive => P.casePrep P.partitive ; StoryTotal => P.accusative})) object.rgl) ;
    cells = table {f => {finite = verbCell verb ilV2V verb.expr f ; rest = addressee.cells ! StoryGen ++
      nonfiniteCell embedded (Inf Inf3Illat) ilV2Root embedded.expr ++
      objectCells objectCase.objectCase f object}} ;
    supported = andB verb.supported (andB addressee.supported (andB embedded.supported object.supported))
    } ;
  TransferToAddressee_VP verb = {rgl = mkVP verb.rgl ; cells = table {f => {finite = verbCell verb ilV3 verb.expr f ; rest = []}} ; supported = verb.supported} ;
  PastPosS subject verbPhrase = {
    rgl = mkS pastTense positivePol (mkCl subject.rgl verbPhrase.rgl) ;
    cells = subject.cells ! StoryNom ++ predicateCells verbPhrase.cells (case subject.number of {StorySg => StoryPastSg ; StoryPl => StoryPastPl}) ;
    supported = andB subject.supported verbPhrase.supported
    } ;
  VerbInitialPastS subject verbPhrase = {
    rgl = verbInitialPastS subject.rgl verbPhrase.rgl ; cells = (verbPhrase.cells ! pastForm subject.number).finite ++ subject.cells ! StoryNom ++ (verbPhrase.cells ! pastForm subject.number).rest ;
    supported = andB subject.supported verbPhrase.supported
    } ;
  AnaphoricPastS subject verbPhrase = {
    rgl = proDropPastS subject.rgl.a verbPhrase.rgl ; cells = predicateCells verbPhrase.cells (pastForm subject.number) ;
    supported = andB subject.supported verbPhrase.supported
    } ;
  AnaphoricAdvPastS subject adverb verbPhrase = {
    rgl = lin S {s = adverb.rgl.s ++ (proDropPastS subject.rgl.a verbPhrase.rgl).s} ;
    cells = adverb.normalCells ++ predicateCells verbPhrase.cells (pastForm subject.number) ;
    supported = andB subject.supported (andB adverb.supported verbPhrase.supported)
    } ;
  PresentProDropS person verbPhrase = {rgl = proDropPresentS person.agr verbPhrase.rgl ; cells = predicateCells verbPhrase.cells person.form ; supported = verbPhrase.supported} ;
  InitialAdvS adverb sentence = {rgl = mkS adverb.rgl sentence.rgl ; cells = adverb.initialCells ++ sentence.cells ; supported = andB adverb.supported sentence.supported} ;
  NegPastExistentialS adverb verb noun = {
    rgl = negPastLocExistN adverb.rgl noun.rgl ;
    cells = adverb.initialCells ++ grammarCell "ei" (tagGroup "NEG.3SG") ++
      nonfiniteCell verb (PastPartAct (AN (NCase Sg Nom))) ilV verb.expr ++ nounCell noun StorySg StoryPart ;
    supported = andB adverb.supported (andB verb.supported noun.supported)
    } ;
  ConditionalS condition conjunction consequence = {
    rgl = lin S {s = condition.rgl.s ++ SOFT_BIND ++ "," ++ conjunction.rgl.s ++ consequence.rgl.s} ;
    cells = condition.cells ++ commaCell ++ conjunction.cells ++ consequence.cells ;
    supported = andB condition.supported (andB conjunction.supported consequence.supported)
    } ;
  CoordS conjunction left right = {
    rgl = mkS conjunction.rgl (mkListS left.rgl right.rgl) ; cells = left.cells ++ conjunction.cells ++ right.cells ;
    supported = andB conjunction.supported (andB left.supported right.supported)
    } ;
  CommaS left right = {rgl = lin S {s = left.rgl.s ++ SOFT_BIND ++ "," ++ right.rgl.s} ; cells = left.cells ++ commaCell ++ right.cells ; supported = andB left.supported right.supported} ;
  SemicolonS left right = {rgl = lin S {s = left.rgl.s ++ SOFT_BIND ++ ";" ++ right.rgl.s} ; cells = left.cells ++ semicolonCell ++ right.cells ; supported = andB left.supported right.supported} ;
  Exclamation_Utt sentence = {s = CAPIT ++ sentence.rgl.s ++ SOFT_BIND ++ "!" ; palaverInterlinear = supportedEnvelope sentence.supported (sentence.cells ++ bangCell)} ;
  Colon_Utt sentence = {s = CAPIT ++ sentence.rgl.s ++ SOFT_BIND ++ ":" ; palaverInterlinear = supportedEnvelope sentence.supported (sentence.cells ++ colonCell)} ;
  AddressImp_Utt adjective1 noun1 adjective2 noun2 verbPhrase = {
    s = CAPIT ++ (mkUtt (mkNP (mkCN adjective1.rgl noun1.rgl))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkNP (mkCN adjective2.rgl noun2.rgl))).s ++ SOFT_BIND ++ "," ++ (mkUtt (mkImp verbPhrase.rgl)).s ++ SOFT_BIND ++ "!" ;
    palaverInterlinear = supportedEnvelope
      (andB adjective1.supported (andB noun1.supported (andB adjective2.supported (andB noun2.supported verbPhrase.supported))))
      (adjectiveCell adjective1 ++ nounCell noun1 StorySg StoryNom ++ commaCell ++ adjectiveCell adjective2 ++
       nounCell noun2 StorySg StoryNom ++ commaCell ++ predicateCells verbPhrase.cells StoryImperative2 ++ bangCell)
    } ;
  AddressImpPeriod_Utt adjective1 noun1 adjective2 noun2 verbPhrase = {
    s = CAPIT ++ (mkUtt (mkNP (mkCN adjective1.rgl noun1.rgl))).s ++ SOFT_BIND ++ "," ++
      (mkUtt (mkNP (mkCN adjective2.rgl noun2.rgl))).s ++ SOFT_BIND ++ "," ++ (mkUtt (mkImp verbPhrase.rgl)).s ++ SOFT_BIND ++ "." ;
    palaverInterlinear = supportedEnvelope
      (andB adjective1.supported (andB noun1.supported (andB adjective2.supported (andB noun2.supported verbPhrase.supported))))
      (adjectiveCell adjective1 ++ nounCell noun1 StorySg StoryNom ++ commaCell ++ adjectiveCell adjective2 ++
       nounCell noun2 StorySg StoryNom ++ commaCell ++ predicateCells verbPhrase.cells StoryImperative2 ++ dotCell)
    } ;
  KnowingPossessionPastS subject action possessor possessed = let
    clause = AnaphoricPastS subject action ;
    knowledge = inf2InstrPossessionAdv know_VS.rgl possessor.rgl be_V.rgl possessed.rgl
    in {
      rgl = lin S {s = clause.rgl.s ++ SOFT_BIND ++ "," ++ knowledge.s} ;
      cells = clause.cells ++ commaCell ++ nonfiniteCell know_VS (Inf Inf2Instr) ilVS know_VS.expr ++
        possessor.cells ! StoryAdess ++ nonfiniteCell be_V (Inf InfPresPart) ilV be_V.expr ++ possessed.cells ! StoryGen ;
      supported = andB clause.supported (andB possessor.supported possessed.supported)
      } ;
  PastPerfectResultS subject be temporal location resultVerb = {
    rgl = pastPerfectResultS subject.rgl be.rgl temporal.rgl location.rgl resultVerb.rgl ;
    cells = subject.cells ! StoryNom ++ verbCell be ilV be.expr StoryPastSg ++
      temporal.normalCells ++ location.normalCells ++ nonfiniteCell resultVerb (PastPartAct (AN (NCase Sg Nom))) ilV resultVerb.expr ;
    supported = andB subject.supported (andB be.supported (andB temporal.supported (andB location.supported resultVerb.supported)))
    } ;
  But_Utt conjunction sentence = {
    s = CAPIT ++ conjunction.rgl.s2 ++ sentence.rgl.s ++ SOFT_BIND ++ "." ;
    palaverInterlinear = supportedEnvelope (andB conjunction.supported sentence.supported) (conjunction.cells ++ sentence.cells ++ dotCell)
    } ;

  Destination_Rel = {prep = to_Prep ; relation = StoryDestination} ;
  StaticLocation_Rel = {prep = in_Prep ; relation = StoryStaticLocation} ;
  Source_Rel = {prep = from_Prep ; relation = StorySource} ;
  ExternalDestination_Rel = {prep = P.casePrep P.allative ; relation = StoryExternalDestination} ;
  ExternalStaticLocation_Rel = {prep = P.casePrep P.adessive ; relation = StoryExternalStaticLocation} ;
  ExternalSource_Rel = {prep = P.casePrep P.ablative ; relation = StoryExternalSource} ;
  SpatialNP_Adv relation nounPhrase = {
    rgl = SyntaxFin.mkAdv relation.prep nounPhrase.rgl ;
    normalCells = case relation.relation of {
      StoryDestination => nounPhrase.cells ! StoryIll ; StoryStaticLocation => nounPhrase.cells ! StoryIness ; StorySource => nounPhrase.cells ! StoryElat ;
      StoryExternalDestination => nounPhrase.cells ! StoryAll ; StoryExternalStaticLocation => nounPhrase.cells ! StoryAdess ; StoryExternalSource => nounPhrase.cells ! StoryAbl} ;
    initialCells = case relation.relation of {
      StoryDestination => nounPhrase.cells ! StoryIll ; StoryStaticLocation => nounPhrase.cells ! StoryIness ; StorySource => nounPhrase.cells ! StoryElat ;
      StoryExternalDestination => nounPhrase.cells ! StoryAll ; StoryExternalStaticLocation => nounPhrase.cells ! StoryAdess ; StoryExternalSource => nounPhrase.cells ! StoryAbl} ;
    supported = nounPhrase.supported
    } ;
  PrepNP_Adv prep nounPhrase = {
    rgl = SyntaxFin.mkAdv prep.rgl nounPhrase.rgl ; normalCells = nounPhrase.cells ! StoryGen ++ prep.cells ;
    initialCells = nounPhrase.cells ! StoryGen ++ prep.cells ; supported = andB prep.supported nounPhrase.supported
    } ;
  Partitive_Object = {objectCase = StoryPartitive} ;
  Total_Object = {objectCase = StoryTotal} ;
  FirstSingular_Person = {agr = Ag Sg P1 ; form = StoryPresent1} ;
  SecondSingular_Person = {agr = Ag Sg P2 ; form = StoryPresent2} ;
  ThirdSingular_Person = {agr = Ag Sg P3 ; form = StoryPresent3} ;

  Greeting_Phrase = {s = "Hei"} ; Leaving_Phrase = {s = "Näkemiin"} ; Gratitude_Phrase = {s = "Kiitos"} ;
  ThanksResponse_Phrase = {s = "Ole hyvä"} ; PoliteAttention_Phrase = {s = "Anteeksi"} ; Apology_Phrase = {s = "Anteeksi"} ;
  Agreement_Phrase = {s = "Kyllä"} ; Disagreement_Phrase = {s = "Ei"} ; BasicPhrase_Utt phrase = unsupportedUtt phrase.s ;

  fox_N = plainN (P.mkN "kettu") ; dog_N = plainN L.dog_N ; cat_N = plainN L.cat_N ; car_N = plainN L.car_N ;
  house_N = plainN L.house_N ; book_N = plainN L.book_N ; apple_N = plainN L.apple_N ; red_A = plainA L.red_A ; cold_A = plainA L.cold_A ;
  once_Adv = storyAdv (P.mkAdv "kerran") "once_Adv" "Kerran" ;
  rooster_N = storyN RegularNominal (P.mkN "kukko") "rooster_N" ; hen_N = storyN RegularNominal (P.mkN "kana") "hen_N" ; go_V = storyV L.go_V "go_V" ;
  sauna_N = storyN RegularNominal (P.mkN "sauna") "sauna_N" ; there_Adv = storyAdv (P.mkAdv "siellä") "there_Adv" "Siellä" ;
  be_V = storyV (lin V vpVerbOlla) "be_V" ; water_N = storyN IStemNominal L.water_N "water_N" ;
  and_Conj = {rgl = rglAndConj ; cells = atomicLexicalCell "ja" ilConj "and_Conj" [] [] ; supported = True} ;
  but_Conj = {rgl = lin Conj {s1 = [] ; s2 = "mutta" ; n = Sg} ; cells = atomicLexicalCell "Mutta" ilConj "but_Conj" [] [] ; supported = True} ;
  command_V2V = storyV (P.mkV "käskeä") "command_V2V" ; fetch_V2 = storyV (P.mkV "hakea") "fetch_V2" ;
  self_Adv = storyAdv (P.mkAdv "itse") "self_Adv" "Itse" ; hit_V2 = storyV (P.mkV "lyödä") "hit_V2" ;
  steam_N = storyN RegularNominal (P.mkN "löyly") "steam_N" ; rise_V = storyV (P.mkV "nousta") "rise_V" ; bench_N = storyN RegularNominal (P.mkN "lava") "bench_N" ;
  toPerson_Prep = {rgl = P.postGenPrep "luo" ; cells = atomicLexicalCell "luo" ilPrep "toPerson_Prep" [] [] ; supported = True} ;
  well_N = storyN RegularNominal (P.mkN "kaivo") "well_N" ; say_V = storyV (P.mkV "sanoa") "say_V" ; good_A = storyA L.good_A "good_A" ;
  dear_A = storyA (P.mkA "armas") "dear_A" ; beautiful_A = storyA L.beautiful_A "beautiful_A" ;
  i_Pron = storyPron (mkNP SyntaxFin.i_Pron) "i_Pron" ;
  this_Pron = storyPron (mkNP this_Quant) "this_Pron" ;
  MentionedNP _ = UsePronNP this_Pron ;
  UsePronNP pronoun = {rgl = pronoun.rgl ; number = StorySg ; cells = table {c =>
    let surface = pronoun.rgl.s ! NPCase (pronounCase c)
    in segmentedLexicalCell surface (pronoun.morphemes ! c)
      ilPron pronoun.expr [] (tagGroup (nominalTag StorySg c))} ; supported = True} ;
  give_V2 = storyV (P.mkV "antaa" "annan" "antoi") "give_V2" ; give_V3 = storyV (P.mkV "antaa" "annan" "antoi") "give_V3" ;
  bring_V2 = storyV (P.mkV "tuoda") "bring_V2" ; bring_V3 = storyV (P.mkV "tuoda") "bring_V3" ;
  cup_N = storyN RegularNominal (P.mkN "kippo") "cup_N" ; bog_N = storyN LongVowelNominal (P.mkN "suo") "bog_N" ; iron_N = storyN RegularNominal (P.mkN "rauta") "iron_N" ;
  smith_N = storyN RegularNominal (P.mkN "seppä") "smith_N" ; awl_N = storyN TohtoriNominal (P.mkN "naskali") "awl_N" ; cobbler_N = storyN TohtoriNominal (P.mkN "suutari") "cobbler_N" ;
  shoe_N = storyN RegularNominal (P.mkN "kenkä") "shoe_N" ; hostess_N = storyN Class10Nominal (P.mkN "emäntä") "hostess_N" ; take_V3 = storyV (P.mkV "viedä") "take_V3" ;
  meanwhile_Adv = storyAdv (P.mkAdv "sillä välin") "meanwhile_Adv" "Sillä välin" ; die_V = storyV (P.mkV "kuolla") "die_V" ;
  know_VS = storyV (P.mkV "tietää") "know_VS" ;
  if_Subj = {rgl = SyntaxFin.if_Subj ; cells = atomicLexicalCell "jos" ilSubj "if_Subj" [] [] ; supported = True} ;
}
