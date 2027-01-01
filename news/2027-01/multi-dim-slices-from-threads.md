# `@a[3;0..3] = ...` from several threads

A store through a multi-dimensional subscript with a range, a `Seq`, a `Rat`, an
enum value or an allomorph (`<2>`) in it did not hold the lock that
`@a[3;1] = 1` holds, and crashed or lost values when several threads stored at the
same time. It holds the lock now, also for arrays whose elements are of type
`Array` or `Hash`.
