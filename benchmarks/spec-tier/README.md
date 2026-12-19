# Specializing-tier fixtures (ADR-22739)

Measurement fixtures for the specializing tier of
[ADR-22739](../../docs/adr/22739-method-level-specializing-tier.md). Each one reproduces, in
code written for the fixture, the method shapes of one of the Anton application benchmarks
(#21074) that mutsu loses to rakudo on:

| fixture | shapes of | what dominates |
|---|---|---|
| `leftist-heap.raku` | Graph's leftist heap (Grid-graph) | private methods with typed parameters and return types, a TWEAK, `Type.new(:$named)`, a destructuring `my`, a comparator closure |
| `trie-merge.raku` | ML::TriesWithFrequencies' merge (Trie-creation) | a role with native and typed-hash attributes, setters, a multi method with a named Bool |
| `trapezoid.raku` | Math::NIntegrate's rule integration (1D-integrals) | array attributes, a region method calling the integrand closure, `~~ Numeric:D` checks |

They live outside the top level of `benchmarks/` on purpose: the bench CI measures
`benchmarks/*.raku` only, and these are sized for 1-2 s of section time on a release build,
which is too long for its callgrind series. Each takes an optional count argument and prints a
checksum that matches `raku`.

Measure them as the `perf-tuning` skill says (paired, warm, profiling build for Ir). The tier's
counters are on the `spec-tier:` line of `MUTSU_VM_STATS=1`, and `MUTSU_SPEC_TIER=off` turns
the tier off for an A/B run.
