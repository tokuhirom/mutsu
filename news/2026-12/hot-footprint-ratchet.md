# CI watches the hot-code footprint

mutsu's hot code is spread over about three times as many cache lines as Raku++'s, because each
dispatch tier is its own code, and nothing measured it: instruction counts do not see it and wall
time is too noisy to (ADR-22730 §1.2). A new `footprint` CI job now runs the two workloads in
`benchmarks/footprint/` under `callgrind --dump-instr=yes` on the release binary `test-suites`
built, and counts the 64-byte lines that hold 90% of executed instructions
(`scripts/footprint.py`, ADR-22730 D2).

A PR that touches code fails when a workload grows by more than 3% over the larger of the
committed baseline (`benchmarks/footprint/baseline.json`) and the latest measurement of `main`,
which the hourly `main` run caches. Over ten consecutive `main` commits the count moved by at
most 0.85% between neighbours and 1% overall. A change that grows the footprint on purpose raises
the baseline in the same PR and says why.

The release (Linux legs) and bench workflows also install bubblewrap, so the PGO module-workload
corpus (ADR-22730 D1) runs sandboxed there.
