# A program's own `trait_mod:<does>` takes the `does` of its declarations

`multi sub trait_mod:<does>(Variable:D $v, Watched) { ... }` was ignored: a
`does` always mixed the role in. The program's candidates are now asked first,
as Rakudo does, for variables, routines, parameters, attributes, classes and
roles, `also does` and the code of an `EVAL` included. What no candidate takes
is composed as before.

A class named as a role is a compile-time error (`C is not composable, so a
variable cannot compose it`), `Variable.willdo` makes a phaser that gets the
variable, and `Supply.min`, `.max` and `.minmax` call their key routine once
for each value.
