abstract PalaverAddress = PalaverLexicon [V, come_V, work_V] ** {
flags coding=utf8 ; startcat=AddressUtterance ;
cat AddresseeNumber ; AddressConvention ; AddressCase ; AddressUtterance ;
fun
  OnePerson, SeveralPeople : AddresseeNumber ;
  Familiar, Respectful : AddressConvention ;
  Address : AddresseeNumber -> AddressConvention -> V -> AddressCase ;
  AddressQuestion : AddressCase -> AddressUtterance ;
}
