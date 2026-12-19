# Specializing tier S0: fixtures, counters and the off switch

Stage S0 of ADR-22739 (hot routine bodies compiled to type-specialized native code, with
guards and deoptimization) adds what the later stages are measured with:

- `benchmarks/spec-tier/`: three fixtures with the method shapes of the Anton benchmarks
  mutsu loses on (Graph's leftist heap, a frequency trie's merge, a trapezoidal integration
  rule), each a 1-2 s loop with a checksum that matches `raku`;
- a `spec-tier:` line in `MUTSU_VM_STATS=1` output: entries, argument-tuple misses,
  specializations, declined routines, guards and deoptimizations by reason;
- `MUTSU_SPEC_TIER=off`, which turns the tier off.

Nothing is compiled by the tier yet, so its counters read zero. On a profiling build the
fixtures run at 1.9x (heap), 2.5x (trapezoid) and 3.3x (trie) of rakudo's section time.
