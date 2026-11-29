# Release and bench builds are profile-guided

mutsu's dispatch-heavy code turned out to be bound by instruction fetch (#19644). On the YAMLish
parse benchmark, 7% of executed instructions missed the L1 instruction cache, against ~0.8% for
rakudo. The code covering 90% of executed instructions spans 328 KiB, against rakudo's 36 KiB.
That is why those benchmark rows swing by up to ~40% depending on the CI runner's CPU, while
rakudo barely moves.

`scripts/pgo-build.sh` now builds the release tarballs and the bench CI's binary profile-guided
(ADR-19644). It builds an instrumented binary, trains it on a 1-in-8 sample of `t/` (never on
`benchmarks/`), and rebuilds with the profile. Measured locally, `@section` medians:

- `method-call` −39%;
- `bench-yaml-parse-big` −33%;
- `bench-multi-dispatch` −32%;
- `bench-string` −26%;
- `bench-ctor` −21%;
- `bench-json-fast-decode` −20%.

Code that was not fetch-bound barely moves: `num-arith` +3%. `bench-hash` measured +13% and is
being re-checked on CI. On the YAMLish workload, L1i misses per iteration fall 31% and the
hot code spans 36% fewer pages.

The cross-compiled macos-x64 tarball is the one target still built without a profile.
