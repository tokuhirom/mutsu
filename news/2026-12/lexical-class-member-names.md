# A type declared in a `my class` is what its name means there

In `my class Shelf { class Iterable { }; method take(Iterable $x) { ... } }` the signature named the
core `Iterable` and refused the class's own objects. A class, role or subset declared inside a
lexical class now hides a type of the same name in parameters, variables and return types too
(#23902).
