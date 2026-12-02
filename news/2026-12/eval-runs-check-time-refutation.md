# `EVAL` refutes a call that will never bind, before the string runs

The CHECK-time refutation ("Calling f(Str) will never work with declared
signature (Int $x)", #18874) only ran on the main unit. An `EVAL`'d string
ran its statements first and failed at run time, and a missing required
named argument even surfaced as the binder's `X::AdHoc`:

```raku
try EVAL q[say "ran"; sub f(Int $x) {}; f("hi")];   # printed "ran" first
```

Now a string `EVAL` judges its unit's calls after its other CHECK-time
checks (#19985): nothing in the string runs, and the error is the EVAL's
compile error.

The refutation's exception now does `X::Comp`
(`X::TypeCheck::Argument+{X::Comp}`), in the main unit too, as rakudo's does.
Several refutations form one `X::Comp::Group`, whose `.panic` is the last
and whose `.sorrows` are the ones before, matching rakudo; the group used to
leave `.panic` empty.

A `RakuAST::Node.EVAL` has no source text to point into, and a unit with a
BEGIN or CHECK phaser reports its verdict after them in rakudo; both are
still left to the run-time check.
