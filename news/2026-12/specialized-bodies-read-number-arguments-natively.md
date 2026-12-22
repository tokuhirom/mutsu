# Native specialized bodies read number arguments themselves

A specialized method body that runs as machine code (ADR-22989) now reads a
positional argument itself when that argument and every one before it is a
plain number, a Bool or a type object. Any other argument, such as a named
Pair written before the positional one, still goes through the executor.
More numeric bodies now qualify for machine code. The trapezoid fixture
(`benchmarks/spec-tier/trapezoid.raku`) drops 13% in instructions against
the executor, up from 9%.

A specialized run without a loop over items no longer allocates or drops
the per-loop item lists, which saves about 130 instructions per call.
