resource PalaverStoryFin = open
  SyntaxFin,
  CatFin,
  ResFin,
  StemFin,
  Prelude
in {
flags coding=utf8 ;

oper
  negPastLocExistN : Adv -> N -> S =
    \adverb,noun ->
      let
        clause = mkClausePol False (\_ -> adverb.s) (agrP3 Sg)
          (insertObj (\\_,_,_ => noun.s ! NCase Sg Part) (predV vpVerbOlla))
      in lin S {
        s = clause.s ! Past ! Simul ! Neg ! SDecl
        } ;

  noSubject : Polarity -> Str = \_ -> [] ;

  verbInitialPastS : NP -> VP -> S =
    \nounPhrase,verbPhrase ->
      let
        clause = mkClausePlus (subjForm nounPhrase verbPhrase.s.sc) nounPhrase.a verbPhrase ;
        sentence = clause.s ! Past ! Simul ! Pos
      in lin S {
        s = sentence.fin ++ sentence.subj ++ sentence.inf ++ sentence.compl ++ sentence.adv ++ sentence.ext
        } ;

  proDropPastS : Agr -> VP -> S =
    \agreement,verbPhrase ->
      let
        clause = mkClausePlus noSubject agreement verbPhrase ;
        sentence = clause.s ! Past ! Simul ! Pos
      in lin S {
        s = sentence.fin ++ sentence.inf ++ sentence.compl ++ sentence.adv ++ sentence.ext
        } ;

  proDropPresentS : Agr -> VP -> S =
    \agreement,verbPhrase ->
      let
        clause = mkClausePlus noSubject agreement verbPhrase ;
        sentence = clause.s ! Pres ! Simul ! Pos
      in lin S {
        s = sentence.fin ++ sentence.inf ++ sentence.compl ++ sentence.adv ++ sentence.ext
        } ;

  inf2InstrPossessionAdv : V -> NP -> V -> NP -> Adv =
    \knowing,possessor,be,possessed -> lin Adv {
      s =
        knowing.s ! Inf Inf2Instr ++
        possessor.s ! NPCase Adess ++
        be.s ! Inf InfPresPart ++
        possessed.s ! NPCase Gen
      } ;

  pastPerfectResultS : NP -> V -> Adv -> Adv -> V -> S =
    \nounPhrase,be,temporal,location,resultVerb ->
      let agreement = verbAgr nounPhrase.a
      in lin S {
        s =
          nounPhrase.s ! NPCase Nom ++
          be.s ! Impf agreement.n agreement.p ++
          temporal.s ++
          location.s ++
          resultVerb.s ! PastPartAct (AN (NCase agreement.n Nom))
        } ;
}
