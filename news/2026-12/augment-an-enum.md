# `augment class` extends an enum

`enum Dir <Up Down>; augment class Dir { method opposite { ... } }` adds the
method to the members and to the type; it used to say that `Dir` does not exist.
Core types such as `ObjAt`, `Signature` and `SetHash`, and a type that a
constant names, can be augmented too.

An `augment` of something that does not exist, or that is closed (a role, a
subset, `Real`), is reported as the compile-time error it is, with the place.
`augment enum`, `augment sub` and `augment module` give rakudo's errors.
