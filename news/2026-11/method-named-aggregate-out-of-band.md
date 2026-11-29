# `:meta(%_)` and `provides => {...}` travel out-of-band too

A method call site's named argument whose value is an `@`/`%` variable or an
array/hash composer (`Dist.new(provides => {...}, depends => [...])`,
`self.bless(|%_, :meta(%_))`) still compiled to a `MakeNamedArg`, although
that op only paired the value as it was: none of these values carries a
`WrapVarRef`. They now join the site's `NamedArgsSpec` like literal values
(#19521), so the site builds the same Pair at its entry, or a lane that binds
by key takes the value without one.

The forwarding-`new` recognizer (`BlessForward::recognize`) matched the
in-band `LoadConst key; value; MakeNamedArg` triples of a
`new(*%_) { self.bless(|%_, :meta(%_)) }` body, so it also accepts the
out-of-band form now: the bare values, keyed by the `bless` call's spec.
Without that the forwarding lane declined bench-ctor's constructor and the
benchmark lost 19%.

Callgrind, `BENCH_DET=1`: `bench-ctor` 233,189,704 -> 231,761,115
instructions (-0.6%); `bench-class` unchanged.
