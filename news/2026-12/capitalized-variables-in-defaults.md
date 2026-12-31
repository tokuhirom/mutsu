# Defaults and `where` clauses read the right `$EPS`

A parameter default, a `where` clause or an attribute default that named a
variable starting with a capital letter (`:$tolerance = 2 * $EPS`) looked it up
by name when it ran. Called from a block, or after an `EVAL`, with its own
`$EPS`, it read that one. It now reads the variable of the scope it is written
in, as lowercase names already did. An omitted parameter whose default computes
with such a variable is also evaluated without setting up the full call frame.
