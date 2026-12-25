# A list bound to a `$` part of a destructured parameter is one item

`-> ($a, $b) { $a.raku }` called with `((1, 2), 3)` now answers `$(1, 2)`, as
any other `$` parameter does and as Rakudo does. It answered `(1, 2)`. A loop
over an `is raw` part (`($a is raw, $b)`) visits the elements of the list.
