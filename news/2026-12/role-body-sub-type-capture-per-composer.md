# A role body's `sub` typed with the role's `::T` checks each composer's `T`

In `role R[::T] { my sub f(T $x) { ... }; method go($v) { f($v) } }`, a call
from `A does R[Int]` now checks `$x` against `Int` and one from
`B does R[Str]` against `Str`. Before, every composer shared one copy of the
sub, so after the first call all of them checked against the last composed
`T` (#22604).
