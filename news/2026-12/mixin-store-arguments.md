# A mixed-in `STORE` gets the right-hand side as it is

A role mixed into an `@` or `%` variable (`@a does R`, or a variable trait's
`$v.var.VAR.^mixin: R`) got every assignment wrapped in a fresh list, so
`@a = 3` called `STORE((3,))` instead of `STORE(3)` and `@a = @b` lost the
Array. `STORE` now receives the right-hand side as Rakudo passes it. A
declaration whose user trait mixed the role in (`my @t is traced = 8`) also
calls `STORE(8, :INITIALIZE)` for its initializer, as a `does` declaration
already did (#21609).
