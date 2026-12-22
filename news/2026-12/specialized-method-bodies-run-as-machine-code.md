# Specialized method bodies run as machine code

A method body that the specializing tier (ADR-22739) has compiled and that
has then run 32 times is now lowered to native code with Cranelift
(ADR-22989, stage N2, first slice). The machine code follows the body's
control flow directly and does the cheap ops itself: constants, `my`
reads and stores of plain numbers, stack shuffles, small-Int and Num
`+ - *`, numeric comparisons, `!` and branches on a `Bool`. Every other op,
and any of these on an operand of another shape (an Int past 48 bits, a Str,
an Int beside a Num), goes back to the executor's own code for that op, so
the two cannot answer differently.

A body whose ops would mostly go back to the executor stays on it: such a
body would only pay the extra calls. On the trapezoid fixture
(`benchmarks/spec-tier/trapezoid.raku`) the instruction count drops 9%.

`MUTSU_SPEC_NATIVE=off` keeps every body on the executor, and
`MUTSU_SPEC_NATIVE=<n>` lowers a body after `n` runs.
