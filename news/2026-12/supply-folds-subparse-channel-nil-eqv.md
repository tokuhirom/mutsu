# Failed subparse, Channel `Nil` and the `&[eqv]` routine form

Three gaps that Supply::Folds' `t/01-fold-and-scan.t` hit, each fixed in
general (#21096):

- A failed `.subparse` is an instance of the invoked grammar (a Grammar is a
  Match subclass), defined but false, and keeps the parse's `:actions`, so it
  passes a `--> G:D` return check as on rakudo.
- A `Nil` sent on a Channel is an element. The channel's receive used `Nil`
  to mean "closed and drained", so `.list`, `.receive`, `for` and `await`
  stopped at a sent `Nil`; `receive_result` now answers `Option`. `.Array`
  stores a sent `Nil` as `Any`.
- A list-context pipe (`@$supply`, `$supply.list`) handed to a built-in
  routine stays a List. It was reified as a Seq, so
  `&infix:<eqv>(@$supply, (1, 2))` (what `cmp-ok ..., &[eqv], ...` calls)
  answered False where the operator form answered True.

Supply::Folds now passes like raku.
