# A module whose metaclass replaces the one of the classes declared after it.
class SupersedingClassHOW is Metamodel::ClassHOW { }
my package EXPORTHOW { package SUPERSEDE { constant class = SupersedingClassHOW } }
