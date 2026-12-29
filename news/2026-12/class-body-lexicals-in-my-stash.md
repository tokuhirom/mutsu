# `MY::` and `OUTER::` in a class body

`MY::<$x>:exists`, `MY::{$k}`, `MY::.keys` and a bind such as
`my $r := MY::<$x>` in the body of a class or role now find what the body
declares: variables, constants, enums and their keys, subsets and rules.
`OUTER::{$k}` with a computed key reads the scope it names, also when an inner
scope has a variable of the same name.

A class body that declares no variable can use its own enums and subsets.
`class C { my enum E <a b>; say a }` died with "Undeclared routine" (#25457).
