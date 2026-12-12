unit module DefiniteReturnEnumA;
enum Type <ASSIGN STORE>;
our sub f(--> ASSIGN) { }
role Event { method kind(--> 'VARIABLE') { } }
role Event[ASSIGN] does Event { method of(::?CLASS:D: --> ASSIGN) { } }
our sub make() { Event[ASSIGN].new }
