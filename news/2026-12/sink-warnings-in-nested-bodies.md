# "Useless use" warnings reach nested bodies

"Useless use of … in sink context" is now reported inside routines, closures,
packages, phasers and `gather`/`do` blocks as well as in the mainline, with the
constructs Rakudo names and in source order. The last statement of a
`when`/`default` block is reported when the topicalizer around it is sunk, and a
block with a `let`, `KEEP`, `UNDO` or `POST` keeps its value (#23398).
