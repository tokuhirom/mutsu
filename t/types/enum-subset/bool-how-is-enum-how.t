use Test;

# `Bool` is the core enumeration: its meta-object is an `EnumHOW`.
plan 3;

is Bool.HOW.^name, 'Metamodel::EnumHOW', 'Bool.HOW is an EnumHOW';
enum Colour <red green>;
is Colour.HOW.^name, 'Metamodel::EnumHOW', 'a declared enum, as before';
is Int.HOW.^name, 'Metamodel::ClassHOW', 'a class stays a ClassHOW';
