# ADR-22730: Lay out mutsu's machine code for module-style workloads (wider PGO corpus, a footprint ratchet, BOLT behind a measurement gate)

- **Status**: Accepted (tokuhirom, 2026-12-19)
- Date: 2026-12-19
- Issue: [#22730](https://github.com/tokuhirom/mutsu/issues/22730), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application benchmarks)
- Follows: [ADR-19644](19644-profile-guided-release-builds.md) (PGO in the release and bench
  builds; its open question 2 asks which training corpus) and
  [ADR-19700](19700-stable-pgo-training-corpus.md) (the stable `t/` sample).
- Related: [#19644](https://github.com/tokuhirom/mutsu/issues/19644) (hot instruction footprint,
  open), [ADR-15737](15737-raku-level-call-path-footprint.md) (call-path footprint).

## Decision question

The open `todo:perf` issues all reduce the number of instructions mutsu executes. On Anton's
benchmarks the larger factor is how slowly those instructions retire. Should mutsu (1) train PGO
on module-style runtime workloads as well as on `t/`, (2) stop its hot code from spreading by
measuring the footprint in CI, and (3) add BOLT only if a measurement on a large enough machine
shows a gain?

## 1. Context

### 1.1 The gap splits into instruction count and time per instruction

The trapezoidal part of 1D-integrals (Math::NIntegrate; two of the script's four integrands,
`nintegrate(..., method => 'trapezoidal-rule')`), main `79bde40f`, 4-core x86_64 container:

| | instructions (callgrind Ir) | user time | Ir per second |
| --- | ---: | ---: | ---: |
| mutsu, PGO release build | 13.4G | 4.2 s | 3.2G |
| mutsu, profiling build (no PGO) | 15.9G | 6.2 s | 2.6G |
| Raku++ 5.12.0 | 8.8G | 1.3 s | 6.7G |

mutsu executes 1.5x Raku++'s instructions and takes 3.3x its time: each instruction costs
about 2.2x as long. The Raku++ count includes parsing the module source on every run, which
mutsu loads precompiled, so the run-time instruction ratio is if anything lower than 1.5x.

This VM exposes no hardware counters (`perf stat` reports every event as not supported), so
the cause is inferred from simulation and from the layout experiments in §1.3.

### 1.2 mutsu's hot code is spread over 3x the cache lines

Footprint of the same workload (the `x²` integrand only), from `callgrind --dump-instr=yes`:
the cache lines, 4 KiB pages and 2 MiB pages that hold 50%, 90% and 99% of executed
instructions.

| | 64 B lines 50% / 90% / 99% | 4 KiB pages 50% / 90% / 99% | lines touched |
| --- | ---: | ---: | ---: |
| mutsu (profiling build) | 994 / 9,586 / 26,407 | 127 / 868 / 2,185 | 132,046 |
| Raku++ 5.12.0 | 134 / 2,860 / 8,509 | 15 / 277 / 770 | 45,062 |

Half of Raku++'s work runs in 8.6 KiB of code, which fits a 32 KiB L1i. Half of mutsu's runs in
62 KiB, and 90% in 600 KiB. The function-level picture agrees: 50% of mutsu's Ir is in 411
functions and 90% in 5,577, against 23 and 212 for Raku++. Cachegrind's simulated L1i misses are
2.3x Raku++'s and its indirect-branch mispredicts 9x; the simulated misses alone do not
account for the whole 2.2x, which is consistent with misses beyond L1 (L2 and iTLB, which
cachegrind does not model for instructions) adding to it.

The spread comes from the shape of the dispatch code, not from one hot function: each call
or operation tries a site lane, then an inline cache, then a plan, then the generic path, and
each tier is its own code. #19644 measured the same pattern on the YAML rows in November.

### 1.3 Layout is a large lever, and the training set matters

PGO (ADR-19644) changes only layout and inlining. Anton's scripts, profiling build vs the PGO
release build of the same commit (`79bde40f`), seconds:

| script | no PGO | PGO | change |
| --- | ---: | ---: | ---: |
| Find-clusters (seeded) | 20.58 | 9.87 | -52% |
| File-imports | 2.75 | 1.23 | -55% |
| Brute-force | 1.26 | 0.56 | -56% |
| Quantile | 12.01 | 6.68 | -44% |
| 1D-integrals | 14.94 | 9.23 | -38% |
| Trie-creation | 59.94 | 43.25 | -28% |
| Grid-graph | 16.06 | 13.22 | -18% |
| Geographic-names | 0.49 | 0.53 | ±0 |

The training corpus today is one in eight `t/` files (1,692 files, 45 s of training on four
jobs). Each test runs briefly, so the profile weights startup, parsing and compilation heavily
and the steady-state dispatch of module code lightly. A trial that added five Anton scripts
(Classification, Quantile, Frequent-sets, nD-integrals, Armenian) to the same `t/` sample and
evaluated on the other scripts (best of two runs each):

| script | t/ only | t/ + 5 scripts | change |
| --- | ---: | ---: | ---: |
| Trie-creation-small (held out) | 3.22 | 2.98 | -7% |
| Trie-creation-native (held out) | 4.43 | 4.25 | -4% |
| Grid-graph (held out) | 12.91 | 11.99 | -7% |
| Find-clusters seeded (held out) | 10.49 | 9.80 | -7% |
| File-imports (held out) | 1.45 | 1.41 | -3% |
| 1D-integrals (held out) | 9.55 | 9.55 | 0% |
| Classification (trained on) | 5.06 | 4.37 | -14% |
| Quantile (trained on) | 6.25 | 5.57 | -11% |

The held-out gain (3-7%) is what a corpus of similar but different code buys. The trained-on
gain (11-14%) shows why the benchmarks themselves must stay out of it.

### 1.4 What was tried for BOLT

`llvm-bolt` 18 is available from the distribution (`apt install llvm-bolt`), so ADR-19644's
"not available in the rustup toolchain" no longer blocks it. A PGO build linked with
`-Wl,--emit-relocs` (160 MB) was built. `llvm-bolt -instrument` was then killed for lack of
memory on the 15 GB container, also with `--thread-count=1`. Sampling mode (`perf2bolt`) needs
hardware branch records, which this VM does not expose. So BOLT's gain is unmeasured.

## 2. Decision

### D1. PGO trains on a module-workload set as well as on `t/`

`scripts/pgo-build.sh` runs a second corpus after the `t/` sample: the test suites of a fixed,
checked-in list of ecosystem distributions whose code is module-style (classes with
attributes and accessors, named arguments, roles, multi methods, hashes of objects). The list
lives in `scripts/pgo-workloads.txt`, one distribution per line with a pinned version.

- **Held out.** The list never includes a distribution any benchmark in `benchmarks/`, the
  rakupp suite or Anton's suite (#21074) loads, directly or as a dependency. A check in
  `make checks` compares the list with those suites' `use` lines and the installed dependency
  closure, and fails on overlap. This keeps ADR-19644's rule that the bench build is not
  trained on what it measures.
- **Budget.** The second corpus may add at most 5 minutes of training on four jobs, with the
  same 60 s limit per file.
- **Stability.** The list is pinned. A change to it is a deliberate commit, with its effect on
  the deterministic bench series noted in the PR, as for ADR-19700.

Expected effect: the §1.3 held-out gain, 3-7% on the module-heavy Anton scripts. A first list
is proposed in the implementing PR with measurements on the held-out scripts.

### D2. A hot-footprint ratchet in CI

A CI job measures the hot code footprint on a fixed workload: the number of 64-byte lines
holding 90% of executed instructions (`callgrind --dump-instr=yes` plus a small parser like
the one used for §1.2) on two workload files kept under `benchmarks/footprint/`, one
module-style method-call workload and one grammar workload. Like the panic-surface ratchet,
the job stores a baseline and fails when a PR grows the count by more than 5%. A PR that
legitimately grows it raises the baseline and says why.

**Cost to CI.**

- **Where it runs.** On the release binary the `test` job already builds, so it adds no build.
  It runs as its own job alongside the test suites, so it is not on their critical path. It runs
  only on PRs that change `src/`, `crates/` or `Cargo.*`; docs-only PRs skip it, as they skip
  the builds.
- **Time.** Each workload file is sized at about 0.3G Ir, which is 1-2 minutes under callgrind
  with `--dump-instr=yes` on one runner core. That makes 2-4 minutes per PR on one runner,
  against the 20-runner budget measured in the CI-throughput work.
- **Noise.** Callgrind is deterministic, but an unrelated change can shift layout and move the
  line count a little. The 5% threshold is set above that drift; the implementing PR measures
  the drift over ten recent `main` commits and sets the threshold from it, never below 3%.

This is what was missing when #19644's source-level work stopped: the footprint is invisible
in instruction counts and noisy in wall time, so new tiers and fallbacks grew it without
anyone seeing it. The ratchet makes it visible on every PR. The source-level splitting work
(cold fallbacks out of line, `#[cold]` on bail paths, giant dispatch functions broken up) then
continues under #19644 with the ratchet as its measure.

### D3. BOLT is adopted only after a measurement on a large machine

BOLT is decided by measurement, not adopted here:

1. A one-off measurement on a machine with at least 32 GB of memory: the PGO build with
   `--emit-relocs`, `llvm-bolt -instrument`, training on the D1 corpus (not on the benchmarks),
   then `llvm-bolt -reorder-blocks=ext-tsp -reorder-functions=cdsort -split-functions
   -split-all-cold -icf=1`.
2. Adopt it in `release.yml` and `bench.yml` only if the held-out Anton scripts and the bench
   rows improve by at least 5% in total, and the binary keeps PIE, RELRO and the other
   protections (the hard rule from #11104 / #11158).
3. If adopted, the BOLT step is pinned to a distribution `llvm-bolt` version and runs only on
   x86_64 Linux. The other targets keep the plain PGO build.
4. If not adopted (under 5%, a protection lost, or the step cannot run in the release
   pipeline's limits), the measurement is recorded on #22730 with its numbers, this D3 is
   closed as "measured, not adopted", and nothing in the build changes. D1 and D2 do not depend
   on D3 and stand either way. D4's huge-page idea is then judged on its own measurement, since
   the hot code was not compacted first.

### D4. Out of scope here

- **Huge pages for text.** Mapping the hot text onto 2 MiB pages addresses the iTLB part of
  §1.2. It needs a 2 MiB-aligned text segment and a remap at startup, which is a runtime code
  change with its own risks. It waits for D3's result: BOLT compacts the hot code first, and
  only then is it clear whether the iTLB cost remains.
- **Fat LTO / `codegen-units=1`.** Measured at -4% L1i misses for a 35 min link in ADR-19644,
  and OOM on the 15 GB machines (ADR-15737). Not revisited.

## 3. Consequences

- The PGO training time grows by up to 5 minutes per release and per bench build.
- Bench rows may step once when D1 lands. The step is noted in the bench data the same way as
  the PGO switch.
- A PR that adds a dispatch tier or a large fallback can fail the D2 ratchet. Its author either
  moves the cold part out of line or raises the baseline with a reason. This is a new
  friction, deliberately.
- None of this changes behavior: PGO, BOLT and the ratchet affect only layout and the build.

## 4. Alternatives

- **Train on Anton's scripts or `benchmarks/`.** 11-14% on the scripts trained on (§1.3), but
  it flatters exactly the numbers used to judge mutsu. Rejected, as in ADR-19644.
- **Train on a larger share of `t/`** (`PGO_SAMPLE=1`). More of the same short tests; it adds
  breadth, not steady-state weight. Not tried here; cheaper to judge after D1.
- **Only source-level work (#19644).** It helps every build, debug and wasm included, but
  without D2 there is no measure that keeps it from regressing, which is how the footprint
  grew back after the November work.

## 5. Open questions

1. Which distributions go in the first D1 list. The implementing PR proposes one with
   measurements.
2. Whether D2's workload files should be the same as the D1 corpus or separate. Separate is
   assumed here, so the ratchet measures code the profile was not trained on.
3. Where D3's measurement runs: a larger GitHub runner, or a developer machine.
