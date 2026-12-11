# A multi family's `.wrap` chain lives on the family, not under its name

ADR-20889 W1 moved a routine's wrap chain into its `RoutineCell`. A multi
family was left keyed by name, because its dispatcher is a fresh code object
for each `&name` mention. That had two visible bugs. A same-named family that
another block declared ran the first block's wrapper. A call through a second
`&g` mention ran the wrapper twice (`w(w(g 4))`).

The family's dispatcher now carries the family's own cell. That cell hangs off
the family's first-declared candidate, one per declaration (keyed by its
compiled routine), so every registration of the declaration shares it. This
matches rakudo, whose family proto is not cloned per scope entry. A wrap dispatch
frame of a dispatcher is keyed by that cell, so `callsame` reaching the
original does not re-enter the chain through a newly built dispatcher.

A scope that adds candidates under an outer family still shares the outer
family's chain. In rakudo that scope derives a proto of its own (#20983).
