# Bench trend no longer draws retired benchmarks

The bench trend page (`scripts/bench-visualize.py`) drew a card for every benchmark that ever
had a row on `bench-data`, including ones that have left the suite. `bench-numbertheory-factor`
was recorded at a single commit (2026-12-06) before it was removed from `benchmarks/`, and its
frozen one-point card read like a live measurement. A benchmark none of whose series (either
JIT lane, nor the whole-script series behind a section headline) has a point within the last
`STALE_AFTER` (30) commits now gets no card; its history stays on `bench-data`.
