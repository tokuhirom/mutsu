# A BEGIN after an operator multi runs at parse time

A `multi` candidate of an operator the program declares at its top level
(`multi sub infix:<+>(Str, Str)`) no longer keeps every later `BEGIN` of the unit in the
BEGIN-time prologue (ADR-20414, #20166). The body's operators reach the operator's family without
naming it, so the parse-time loader installs every operator family the open scopes declare for
the `BEGIN`'s run, and takes it out again afterwards. The VM's operator consults those candidates
before the core operator, as it does in the unit's run. A candidate of a block or a routine still
waits for the prologue: a class that scope declares later must see the operator in its methods,
which a parse-time compose does not yet do.

A family that no `proto` closes and that extends a core routine (`multi sub say(Str)`) is now
installed the same way, so a `BEGIN` that calls `say` runs at parse time too. The closed analysis
also accepts a re-dispatcher named as a bare term (`callsame`) inside a `BEGIN`'s wrapper.
