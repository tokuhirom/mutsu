# `$P::q` is the variable of the `P` the code sees

With a `my class P` or `my package P` in a block and another `P` outside it,
`$P::q` could read or write the variable of the outer one: `$P::q++`, a list
assignment, `my $r := $P::q`, a store into `@P::a` and a block of `.map` all
did. A constant `P::c`, a `proto` called as `P::p(1)` and a sub that the inner
`P` does not have were taken from the outer one too. The compiler now names the
variable of the package that the scope declares.

`$GLOBAL::P::q`, `GLOBAL::P::f()` and `::('GLOBAL::P::c')` always mean the
outer one.
