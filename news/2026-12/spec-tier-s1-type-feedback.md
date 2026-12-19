# Specializing tier S1: type feedback

Stage S1 of ADR-22739 records what the specializing compiler of stage S2 will specialize on.
Every routine body counts its entries; from its 50th entry to its 1,000th, its numeric ops
record their operands' kinds and its method calls record their receiver's and result's kind
(Int, Num, Str, Bool, Array, Hash, an instance of class C, a type object, ...; two kinds per
operand, then megamorphic). The feedback lives with the body's JIT state
(`mutsu_core::opcode::spec_profile`); `MUTSU_VM_STATS=1` reports how many bodies started and
finished recording, and `MUTSU_SPEC_TIER=off` turns it off.

Measured cost (callgrind, profiling build, tier on against off): +0.14% on the leftist-heap
fixture, +0.41% trapezoid, +0.18% trie-merge, +0.49% `poly-call`, within ±0.1% on
`method-call`, `bench-class`, `bench-fib` and `bench-ctor`: inside the stage's 1% budget.
