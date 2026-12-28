# `.assuming(*)` for slurpies, `.cando` with unknown named arguments

- `(sub (*@a) { @a }).assuming(*, 2)(1)` is `[* 2 1]`: a `*` leaves a place open
  only for a parameter that takes a single value; a slurpy or a capture gets the
  `*` as a value. `Inf` is always a value.
- `(sub f($a) {}).cando(\(1, :x))` finds `f`: a signature without named
  parameters, a `where` clause or a subset type is not asked about named
  arguments.
- `.assuming(:x(1))` of a multi no longer dies with "Unexpected x"; its
  candidates decide at the call.
