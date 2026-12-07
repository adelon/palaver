concrete PalaverCourseEngInterlinear of PalaverCourse = open
  PalaverInterlinear,
  Prelude
in {
flags coding=utf8 ;

param
  StoryNumber = StorySg | StoryPl ;

oper
  storyN : Str -> Str -> Str -> Str -> {sg : Str ; pl : Str ; article : Str ; expr : Str} =
    \singular,plural,article,expr -> {sg = singular ; pl = plural ; article = article ; expr = expr} ;
  storyAdv : Str -> Str -> {s : Str ; cells : Str} =
    \surface,expr -> {s = surface ; cells = lexicalCell surface ilAdv expr [] []} ;
  storyV : Str -> Str -> {past : Str ; expr : Str} =
    \past,expr -> {past = past ; expr = expr} ;
  storyV2 : Str -> Str -> {past : Str ; expr : Str} =
    \past,expr -> {past = past ; expr = expr} ;
  nounCell : Str -> Str -> Str -> Str = \surface,expr,tag ->
    lexicalCell surface ilN expr [] (tagGroup tag) ;
  storyNP : Str -> Str -> StoryNumber -> {s : Str ; number : StoryNumber ; copula : Str ; cells : Str} =
    \surface,expr,num -> {
      s = surface ; number = num ;
      copula = case num of {StorySg => "is" ; StoryPl => "are"} ;
      cells = nounCell surface expr (case num of {StorySg => "NOM.SG" ; StoryPl => "NOM.PL"})
      } ;
  pronounCell : Str -> Str -> Str -> Str = \surface,expr,tag ->
    lexicalCell surface ilPron expr [] (tagGroup tag) ;
  verbCell : Str -> Str -> Str = \surface,expr ->
    lexicalCell surface ilV expr [] (tagGroup "PST") ;
  verb2Cell : Str -> Str -> Str = \surface,expr ->
    lexicalCell surface ilV2Root expr [] (tagGroup "PST") ;
  grammar : Str -> Str -> Str = \surface,tag -> grammarCell surface (tagGroup tag) ;
  storyUtt : Str -> Str -> {s : Str ; cells : Str ; palaverInterlinear : Str} =
    \surface,cells -> {s = surface ; cells = cells ; palaverInterlinear = cellsEnvelopeV2 cells} ;

lincat
  N = {sg : Str ; pl : Str ; article : Str ; expr : Str} ;
  A = {s : Str} ;
  S = {s : Str ; cells : Str} ;
  NP = {s : Str ; number : StoryNumber ; copula : Str ; cells : Str} ;
  NPList = {s : Str ; lastS : Str ; prefixCells : Str ; lastCells : Str} ;
  VP = {past : Str ; cells : Str} ;
  V = {past : Str ; expr : Str} ;
  V2 = {past : Str ; expr : Str} ;
  V3 = {s : Str} ;
  V2V = {s : Str} ;
  VS = {s : Str} ;
  Adv = {s : Str ; cells : Str} ;
  Conj = {s : Str ; cells : Str} ;
  Pron = {s : Str ; copula : Str ; expr : Str} ;
  Prep = {s : Str} ;
  Subj = {s : Str} ;
  ObjectCase = {s : Str} ;
  SubjectPerson = {s : Str} ;
  SpatialRelation = {s : Str} ;
  Utt = {s : Str ; cells : Str ; palaverInterlinear : Str} ;
  BasicPhrase = {s : Str ; cells : Str} ;

-- Make linearization fail when a tree uses a function with no English
-- interlinear lin. GF's default lindef would put the function's name (e.g.
-- water_N) into every string field, and it would be shown as a gloss.
lindef
  N, S, NP, NPList, VP, V, V2, Adv, Conj, Pron, Utt, BasicPhrase = \_ -> variants {} ;

lin
  Sentence_Utt sentence = storyUtt
    (CAPIT ++ sentence.s ++ SOFT_BIND ++ ".")
    (sentence.cells ++ dotCell) ;

  IndefNP noun = storyNP (noun.article ++ noun.sg) noun.expr StorySg ;
  DefNP noun = storyNP ("the" ++ noun.sg) noun.expr StorySg ;
  BareNP noun = storyNP noun.sg noun.expr StorySg ;
  ThisNP noun = storyNP ("this" ++ noun.sg) noun.expr StorySg ;
  IndefPluralNP noun = storyNP noun.pl noun.expr StoryPl ;
  DefPluralNP noun = storyNP ("the" ++ noun.pl) noun.expr StoryPl ;
  UsePronNP pronoun = {
    s = pronoun.s ; number = StorySg ; copula = pronoun.copula ;
    cells = pronounCell pronoun.s pronoun.expr "NOM"
    } ;

  BaseNPList first second = {
    s = first.s ; lastS = second.s ; prefixCells = first.cells ; lastCells = second.cells
    } ;
  ConsNPList first rest = {
    s = first.s ++ SOFT_BIND ++ "," ++ rest.s ; lastS = rest.lastS ; prefixCells = first.cells ++ commaCell ++ rest.prefixCells ;
    lastCells = rest.lastCells
    } ;
  ConjNPList conjunction values = {
    s = values.s ++ conjunction.s ++ values.lastS ; number = StoryPl ; copula = "are" ;
    cells = values.prefixCells ++ conjunction.cells ++ values.lastCells
    } ;

  UseV_VP verb = {
    past = verb.past ; cells = verbCell verb.past verb.expr
    } ;
  AdvVP verbPhrase adverb = {
    past = verbPhrase.past ++ adverb.s ; cells = verbPhrase.cells ++ adverb.cells
    } ;
  ComplV2_VP verb _ object = {
    past = verb.past ++ object.s ; cells = verb2Cell verb.past verb.expr ++ object.cells
    } ;
  ClimbInto_VP object = {
    past = "climbed into" ++ object.s ;
    cells = verb2Cell "climbed into" "climbInto_V2" ++ object.cells
    } ;
  PastPosS subject verbPhrase = {
    s = subject.s ++ verbPhrase.past ; cells = subject.cells ++ verbPhrase.cells
    } ;
  InitialAdvS adverb sentence = {
    s = adverb.s ++ SOFT_BIND ++ "," ++ sentence.s ;
    cells = adverb.cells ++ commaCell ++ sentence.cells
    } ;
  PresentPredNP_S subject complement = {
    s = subject.s ++ subject.copula ++ complement.s ;
    cells = subject.cells ++ grammar subject.copula "PRS" ++ complement.cells
    } ;
  InitialPastExistentialS adverb nounPhrase = {
    s = adverb.s ++ grammarSurface ++ nounPhrase.s ;
    cells = adverb.cells ++ grammar "there" "EXPL" ++ grammar copulaSurface "PST" ++ nounPhrase.cells
    } where {
      copulaSurface : Str = case nounPhrase.number of {StorySg => "was" ; StoryPl => "were"} ;
      grammarSurface : Str = "there" ++ copulaSurface
      } ;
  InitialPastExistentialAdvS initial nounPhrase trailing = {
    s = initial.s ++ SOFT_BIND ++ "," ++ "there" ++ copulaSurface ++ nounPhrase.s ++ trailing.s ;
    cells = initial.cells ++ commaCell ++ grammar "there" "EXPL" ++ grammar copulaSurface "PST" ++ nounPhrase.cells ++ trailing.cells
    } where {
      copulaSurface : Str = case nounPhrase.number of {StorySg => "was" ; StoryPl => "were"}
      } ;
  SeeMittenMoving_S subject = {
    s = subject.s ++ "saw the mitten moving" ;
    cells = subject.cells ++ verb2Cell "saw" "see_V2" ++
      nounCell "the mitten" "mitten_N" "ACC.SG" ++ grammar "moving" "PRS.PTCP"
    } ;

  WhoIn_Utt container = storyUtt
    ("Who is in" ++ container.s ++ SOFT_BIND ++ "?")
    (grammar "Who" "INT" ++ grammar "is" "PRS" ++ grammar "in" "PREP" ++ container.cells ++ questionCell) ;
  WhoAreYou_Utt = storyUtt
    ("Who are you" ++ SOFT_BIND ++ "?")
    (grammar "Who" "INT" ++ grammar "are" "PRS" ++ grammar "you" "NOM" ++ questionCell) ;
  CanIComeInToo_Utt = storyUtt
    ("Can I come in too" ++ SOFT_BIND ++ "?")
    (grammar "Can" "MOD" ++ pronounCell "I" "i_Pron" "NOM" ++ grammar "come" "INF" ++ grammar "in" "ADV" ++ grammar "too" "ADV" ++ questionCell) ;
  YesComeIn_Utt = storyUtt
    ("Yes" ++ SOFT_BIND ++ "." ++ "Come in" ++ SOFT_BIND ++ ".")
    (grammar "Yes" "AFF" ++ dotCell ++ grammar "Come" "IMP" ++ grammar "in" "ADV" ++ dotCell) ;
  NP_Utt nounPhrase = storyUtt
    (CAPIT ++ nounPhrase.s ++ SOFT_BIND ++ ".")
    (nounPhrase.cells ++ dotCell) ;
  Concat_Utt first second = storyUtt
    (first.s ++ second.s)
    (first.cells ++ second.cells) ;
  Grunt_Utt = storyUtt
    ("Grunt" ++ SOFT_BIND ++ "," ++ "grunt" ++ SOFT_BIND ++ "," ++ "grunt" ++ SOFT_BIND ++ "!")
    (grammar "Grunt" "INTERJ" ++ commaCell ++ grammar "grunt" "INTERJ" ++ commaCell ++ grammar "grunt" "INTERJ" ++ bangCell) ;

  Agreement_Phrase = {s = "Yes" ; cells = grammar "Yes" "AFF"} ;
  BasicPhrase_Utt phrase = storyUtt phrase.s phrase.cells ;

  Total_Object = {s = []} ;

  and_Conj = {s = "and" ; cells = lexicalCell "and" ilConj "and_Conj" [] []} ;
  once_Adv = storyAdv "once" "once_Adv" ;
  oneDay_Adv = storyAdv "one day" "oneDay_Adv" ;
  then_Adv = storyAdv "then" "then_Adv" ;
  so_Adv = storyAdv "so" "so_Adv" ;
  now_Adv = storyAdv "now" "now_Adv" ;
  togetherInside_Adv = storyAdv "together inside" "togetherInside_Adv" ;
  suddenly_Adv = storyAdv "suddenly" "suddenly_Adv" ;
  everywhere_Adv = storyAdv "everywhere" "everywhere_Adv" ;

  oldMan_N = storyN "old man" "old men" "an" "oldMan_N" ;
  mitten_N = storyN "mitten" "mittens" "a" "mitten_N" ;
  tinyMouse_N = storyN "tiny mouse" "tiny mice" "a" "tinyMouse_N" ;
  mouse_N = storyN "mouse" "mice" "a" "mouse_N" ;
  tinyMouseName_N = storyN "Tiny Mouse" "Tiny Mice" [] "tinyMouseName_N" ;
  littleFrog_N = storyN "little frog" "little frogs" "a" "littleFrog_N" ;
  littleFrogName_N = storyN "Little Frog" "Little Frogs" [] "littleFrogName_N" ;
  quickHare_N = storyN "quick hare" "quick hares" "a" "quickHare_N" ;
  quickHareName_N = storyN "Quick Hare" "Quick Hares" [] "quickHareName_N" ;
  fox_N = storyN "fox" "foxes" "a" "fox_N" ;
  sisterFoxName_N = storyN "Sister Fox" "Sister Foxes" [] "sisterFoxName_N" ;
  wolf_N = storyN "wolf" "wolves" "a" "wolf_N" ;
  brotherWolfName_N = storyN "Brother Wolf" "Brother Wolves" [] "brotherWolfName_N" ;
  bear_N = storyN "bear" "bears" "a" "bear_N" ;
  bigBearName_N = storyN "Big Bear" "Big Bears" [] "bigBearName_N" ;
  boar_N = storyN "wild boar" "wild boars" "a" "boar_N" ;
  proudBoarName_N = storyN "Proud Boar" "Proud Boars" [] "proudBoarName_N" ;
  hunter_N = storyN "hunter" "hunters" "a" "hunter_N" ;
  animal_N = storyN "animal" "animals" "an" "animal_N" ;
  pelt_N = storyN "pelt" "pelts" "a" "pelt_N" ;

  comeBy_V = storyV "came by" "comeBy_V" ;
  hopBy_V = storyV "came hopping by" "hopBy_V" ;
  runBy_V = storyV "came running by" "runBy_V" ;
  walkBy_V = storyV "came walking by" "walkBy_V" ;
  sitDown_V = storyV "sat down" "sitDown_V" ;
  sit_V = storyV "sat" "sit_V" ;
  lose_V2 = storyV2 "lost" "lose_V2" ;
  climbInto_V2 = storyV2 "climbed into" "climbInto_V2" ;
  see_V2 = storyV2 "saw" "see_V2" ;
  fireAt_V2 = storyV2 "fired at" "fireAt_V2" ;

  i_Pron = {s = "I" ; copula = "am" ; expr = "i_Pron"} ;
  he_Pron = {s = "he" ; copula = "is" ; expr = "he_Pron"} ;
  InanimatePronNP _ = {
    s = "it" ; number = StorySg ; copula = "is" ; cells = grammar "it" "3SG.INAN"
    } ;
}
