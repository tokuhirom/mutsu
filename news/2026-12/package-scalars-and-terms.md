# `$P::x` is never the constant, enum value or class `P::x`

`module M { constant c = 4 }; say $M::c` used to answer in some places with the
constant, and a write such as `$M::c[1] = 3` was lost. A constant of a package is
now stored apart from the package's `$` variables, so `$M::c`, `$E::a` for an enum
value and `$M::C` for a class name the variable only, as in Rakudo.
