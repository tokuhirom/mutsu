# Subs with parameters of your own types are cheaper to call

`sub f(Config :$c)`, `sub f(Mode $m)` with an enum, a type object passed to
`sub f(Shape $s)`, and an omitted parameter of such a type used to leave the
light call path; they now stay on it. An omitted parameter, and the check of a
default, also use the type the routine's own scope names: a caller's lexical
type of the same name no longer takes its place.
