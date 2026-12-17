# Small `Rat` values run in the native loop kernel

ADR-22521 R1. A loop kernel now holds a `Rat` whose numerator and denominator fit in 64 bits as
two machine words. Rat literals, `+`, `-` and `*` with `Int` or `Rat` operands, comparisons, and
`.numerator` / `.denominator` run natively. The arithmetic calls the same reducing helper the
interpreter uses, so every result is the reduced `Rat` the generic path gives. A result whose
parts leave 64 bits bails back to the generic path, which then degrades or widens it as before.
An accumulator that starts as `Int 0` is admitted on the kernel's retry, once it holds a `Rat`.
`FatRat` still declines. `MUTSU_KERNEL_RAT=off` turns the Rat lane off.

Raku++'s `rats` kernel went from about 110 ms to about 30 ms. rakupp 5.12 takes about 35 ms and
rakudo about 450 ms.
