# A lazy `gather` suspends in the routines it calls

`gather { f() }` is now lazy when the `take` is in `f`. With an endless loop
in `f` mutsu never answered and its memory kept growing. Each pull now runs
`f`, or a method or closure the body calls, only up to its next `take`
(#23779).

Two older faults of a suspended `gather` are fixed too. A `do` block with
variables of its own lost the values after its first `take`, and a `sub`
declared in the body forgot the variables it had closed over.
