-- A narrow existential helper for the natural Swedish Story translation.
-- The public RGL existential inserts expletive "det"; this construction
-- keeps the grammatical and idiomatic presentational order used here.
resource PalaverStorySwe = open
  SyntaxSwe,
  CatSwe,
  ResSwe,
  MorphoSwe,
  ParadigmsSwe,
  IrregSwe,
  Prelude
in {
flags coding=utf8 ;

oper
  negPastLocExistN : Adv -> N -> S =
    \adverb,noun ->
      let
        negativeNoun = case noun.g of {
          Utr => "ingen" ;
          Neutr => "inget"
          } ++ noun.s ! Sg ! Indef ! Nom ;
        clause = mkClause [] (agrP3 neutrum Sg)
          (insertObj (\\_ => negativeNoun) (predV (depV finna_V)))
      in mkS adverb (mkS pastTense positivePol (lin Cl clause)) ;
}
