# A class body's constant no longer leaks into its sibling classes

Several classes in one `package P { }` block that each declared `constant kk`
shared one binding: from the second class body on, the declaration wrote
through the first body's leaked `\kk` in the package block's env, and was never
kept as that class's own static. Every class's methods then read the value of
the last body (`P::R.t` answered `f` for `class F`'s constant). A sigil-less
constant, `our` or `my`, now counts among the names a class body declares, so
it is persisted per class and unbound from the enclosing env when the body ends
(#21956). Avro's `Avro::Schema` has this shape (`constant type` in six classes);
`t/02-Schema-Parsing.t` goes from 29 to 30 of 33.
