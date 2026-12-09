# A `BEGIN` calls a scope routine that closes over its scope's variables

A `BEGIN` in a block or a routine that called a `sub` of a scope around it was
kept in the BEGIN-time prologue when that `sub` read or wrote a variable of its
scope (`{ my $n; sub bump { $n++ }; BEGIN { bump; bump } }`): the parse-time
install only let such a routine reach the unit's top-level variables. The
`BEGIN` held back every later `BEGIN` of the unit.

Such a routine now reaches the scope variables it sees as the `BEGIN` does,
those no scope between its own and the `BEGIN`'s rebinds, through the same
parse-time copies the `BEGIN` reaches; a scalar it reaches is bound in a cell for
the run, so what the routine writes is what the `BEGIN` reads and what the
replay leaves in the block.

A routine the unit or a scope around the `BEGIN` declares also shadows a core
routine of its name at parse time (`sub get { ... }`, `sub uc($x) { ... }`), as
a lexical routine does on rakudo; the loader used to decline such a `BEGIN`
as naming a core routine the unit provides (ADR-20414, #20166).
