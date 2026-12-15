# A `handles` delegated call no longer detaches a closure's captured variable

Calling a `handles`-delegated method on a closure's captured outer variable
(`$css.measure(:font-size)` with `has $!calc handles <measure>`, inside a
pointy block or a `subtest`) rebound the variable's name to the updated
instance by replacing its shared cell. The closure kept writing the cell, so
a later `$css = ...` was lost to every by-name reader. The mutating method
call paths now write the updated invocant through the variable's cell.
CSS::Properties' t/inherit.t passes again.
