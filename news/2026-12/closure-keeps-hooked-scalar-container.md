# Stores through a binding cell reach a hooked Scalar's descriptor

A parse-time `BEGIN` replay rebinds a variable to the pad container its trait
handlers ran against. A closure created over a rebound variable captures it
through a binding cell, which holds the container (#9237). A store through
the binding cell was checked against the binding cell itself, which has no
constraint of its own. So a custom Scalar descriptor (ADR-20492) on the
container was skipped by the closure's stores, and by the frame's own later
stores too. `nqp::getattr` of its `'$!descriptor'` also answered the binding
cell's standard descriptor.

`coerce_container_cell_store` now checks a store through a binding cell
against the container the cell holds, and the descriptor ops look through it
the same way. A routine's store into a compunit lexical's cell
(`sub f { $w = 4 }`) also goes through the cell's checks now. Before, it
wrote the cell directly. `my $w is traced = 1; my &c = { $w = 3 }` traces
both stores and type-checks the closure's, as on rakudo (#21329).
