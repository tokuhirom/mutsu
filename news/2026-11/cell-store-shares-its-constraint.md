# A store through a container cell shares its constraint instead of copying it

A variable that lives in a shared cell -- a mainline variable, or one a closure
captures -- checks the cell's own constraint on every store. The store cloned
that `CellConstraint` out of the cell's lock: its `of`-type name and the
variable name kept for the error message, two `String` allocations and two
frees per store, even for `$i = $i + 1` on a captured `my int $i`.

The constraint now lives behind an `Arc`, so a store takes a reference-count
bump, and a constraint that checks nothing (`of Any` or `Mu`, no `where`) is
recognised under the lock and not taken at all.

The store went from 960 to 498 instructions, and a mainline loop of
`P.new(...)` with a captured `my int $i` counter from 10 to 8 allocations per
iteration (callgrind).
