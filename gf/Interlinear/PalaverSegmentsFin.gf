-- Adapted from the GF Resource Grammar Library. See ../licenses/GF-RGL-LICENSE.
resource PalaverSegmentsFin = open ResFin, Prelude in {
flags coding=utf8 ;
param
  NominalFamily = RegularNominal | Class10Nominal | LongVowelNominal | IStemNominal | TohtoriNominal ;
oper
  segmentTail : Predef.Int -> Str -> Str = \n,word -> Predef.tk n word + "-" + Predef.dp n word ;
  segmentZero : Str -> Str = \word -> word + "-Ø" ;
  segmentPlural : Predef.Int -> Str -> Str = \n,word -> segmentTail 1 (Predef.tk n word) + "-" + Predef.dp n word ;
  nominalSegments : NominalFamily -> NForm -> Str -> Str = \family,form,word -> case form of {
    NCase Sg Nom => segmentZero word ;
    NCase Sg Gen => segmentTail 1 word ;
    NCase Sg Part => segmentTail (case family of {LongVowelNominal | IStemNominal => 2 ; _ => 1}) word ;
    NCase Sg Illat => segmentTail (case family of {LongVowelNominal => 3 ; _ => 2}) word ;
    NCase Sg _ => segmentTail 3 word ;
    NCase Pl Nom => segmentTail 1 word ;
    NCase Pl Gen => segmentPlural (case family of {LongVowelNominal | TohtoriNominal => 3 ; _ => 2}) word ;
    NCase Pl Part => segmentPlural (case family of {LongVowelNominal | TohtoriNominal => 2 ; _ => 1}) word ;
    NCase Pl Illat => segmentPlural (case family of {Class10Nominal | IStemNominal => 2 ; _ => 3}) word ;
    NCase Pl _ => segmentPlural 3 word ;
    _ => word
    } ;
}
