# `my (...) := ...` binds as a routine binds its arguments

`my (Int $a, Str $b) := ("y", "x")` is an `X::TypeCheck::Binding::Parameter`,
`my ($a is rw) := (5,)` is refused, and `my ($a, $b) := (1,)` says whose code
got too few positionals, as in Rakudo (#23638). `is rw` and sigilless names of
the list bind the elements of an array on the right.

A Range on the right has no positional parts: `my ($a, *@r) := 1..5` dies.
Write `|(1..5)` or `(1..5).list`.
