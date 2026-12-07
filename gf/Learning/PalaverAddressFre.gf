concrete PalaverAddressFre of PalaverAddress = PalaverLexiconFre [V, come_V, work_V] **
  open SyntaxFre, Prelude in {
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
  addressee : {n : Count} -> {c : Convention} -> SyntaxFre.Pron =
    \number,convention -> case convention.c of {
    Formal => case number.n of {One => youPol_Pron ; Several => youPl_Pron} ;
    Informal => case number.n of {One => youSg_Pron ; Several => youPl_Pron}
  } ;
}
