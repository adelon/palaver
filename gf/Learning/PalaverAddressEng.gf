concrete PalaverAddressEng of PalaverAddress =
  PalaverLexiconEng [V, come_V, work_V] **
  open SyntaxEng, Prelude in {
flags coding=utf8 ;
param Count = One | Several ; Convention = Informal | Formal ;
lincat
  AddresseeNumber = {n : Count} ;
  AddressConvention = {c : Convention} ;
  AddressCase, AddressUtterance = {s : Str} ;
lin
  OnePerson = {n = One} ;
  SeveralPeople = {n = Several} ;
  Familiar = {c = Informal} ;
  Respectful = {c = Formal} ;
  Address number convention verb =
    mkUtt (mkQS (mkCl (mkNP (addressee number convention)) (progressiveVP (mkVP verb)))) ;
  AddressQuestion c = {s = c.s ++ "?"} ;
oper
  addressee : {n : Count} -> {c : Convention} -> SyntaxEng.Pron =
    \number,convention -> case number.n of {One => youSg_Pron ; Several => youPl_Pron} ;
}
