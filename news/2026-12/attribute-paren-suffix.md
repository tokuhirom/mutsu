# An attribute's parenthesized suffix is accepted

Test::Lab's `has Code %.behaviors(Str);` failed to parse ("Two terms in a
row"), so `Test::Lab::Experiment` did not load. Rakudo accepts a
parenthesized suffix after an attribute's name, whatever its sigil, and
discards it: `has %.b(Int)` still has the default `Str(Any)` key type. mutsu
now does the same; the suffix is still parsed as an expression list, so its
brackets and quotes balance (#20552). `my %h(Str)` stays the reserved-syntax
error it is in rakudo.
