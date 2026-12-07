concrete PalaverAddressGer of PalaverAddress =
  PalaverLexiconGer [V, come_V, work_V] **
  open SyntaxGer, Prelude in {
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
    mkUtt (mkQS (mkCl (mkNP (addressee number convention)) verb)) ;
  AddressQuestion c = {s = c.s ++ "?"} ;
oper
  addressee : {n : Count} -> {c : Convention} -> SyntaxGer.Pron =
    \number,convention -> case convention.c of {
    Formal => youPol_Pron ;
    Informal => case number.n of {One => youSg_Pron ; Several => youPl_Pron}
  } ;
}
