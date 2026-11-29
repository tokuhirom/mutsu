# ADR-19644: Profile-guided release and bench builds

- **Status**: Accepted (maintainer, via orchestrator chat, 2026-11-29; condition: verify the macOS release legs with a `workflow_dispatch` of release.yml before the next `v*` tag)

## Context

#19644 found that mutsu's dispatch-heavy code is bound by instruction fetch, not
by the number of instructions it executes. Measured with cachegrind on the
`bench-yaml-parse-big` workload (release build of `d4364bf22`, per iteration):

| | Ir | L1i misses | misses/Ir | hot code covering 90% of Ir |
|---|---:|---:|---:|---:|
| mutsu | 62.6M | 4.50M | 7.2% | 328 KiB / 537 pages |
| rakudo 2026.11 | ~349M | ~2.7M | ~0.8% | 36 KiB / 62 pages |

The misses are diffuse: 106 functions hold half of them and 687 hold 90%. The
largest dispatch functions are 27-41 KB of machine code each and touch
hundreds of cache lines per call. Most of that code is cold code compiled
inline between the hot blocks.

This makes the bench CI's wall-clock series bimodal by host CPU. The hosted
pool mixes AMD EPYC 9V74 and Intel Xeon 6975P-C machines (`bench-runners.tsv`).
On the slower host the dispatch-heavy rows lose 25-42% more than rakudo does.

A profile-guided build fixes code layout without touching the source. Measured
locally at `264317e23` with the decision's own recipe below (training on a
1-in-8 sample of `t/`, so no benchmark is trained on), median of 7 interleaved
`@section` runs:

| benchmark (`@section`) | plain | PGO | |
|---|---:|---:|---:|
| bench-yaml-parse-big | 0.0330 | 0.0221 | −33% |
| bench-multi-dispatch | 0.3514 | 0.2384 | −32% |
| method-call | 0.0137 | 0.0083 | −39% |
| bench-string | 0.0236 | 0.0174 | −26% |
| bench-grammar-parse | 0.0138 | 0.0108 | −22% |
| bench-ctor | 0.0301 | 0.0239 | −21% |
| bench-json-fast-decode | 0.1245 | 0.0995 | −20% |
| bench-regex-capture | 0.0571 | 0.0498 | −13% |
| bench-class | 0.0184 | 0.0160 | −13% |
| bench-tak | 0.0122 | 0.0110 | −9% |
| num-arith (JIT-compiled loop) | 0.0120 | 0.0124 | +3% |
| bench-hash | 0.0057 | 0.0064 | +13% |

Cachegrind on yaml-big, per iteration: Ir 62.3M → 57.5M, L1i misses 4.47M →
3.07M (−31%), pages covering 90% of Ir 547 → 350 (−36%). An earlier trial
trained on `benchmarks/` (minus the yaml files) gave a larger wall-clock gain
(−43% yaml-big) but executed 43% *more* instructions. Either way the gain comes
from layout, not from instruction count. Fat LTO with `codegen-units=1`, the
other build-level lever, gave −2% Ir and −4% L1i misses for a ~35 min
single-threaded link, so it is not part of this decision.

`bench-hash` (+13%) is the one regression in the table. Whether it is noise on
this 4-core box or a real cost of `t/`-shaped training is one of the open
questions.

## Decision

Build the shipped native binaries and the bench CI's binary profile-guided,
with one script, `scripts/pgo-build.sh`:

1. Build an instrumented `mutsu` (`-Cprofile-generate`) in a separate target
   dir.
2. Run it over the **training corpus**: every 8th file of the sorted `t/**/*.t`
   list, with a 60 s limit per file. A file's pass/fail does not matter.
3. Merge the profiles with `llvm-profdata` from the toolchain's own
   `llvm-tools` rustup component. A profile is only readable by the LLVM that
   wrote it, so the component follows the pinned `rust-toolchain` version and a
   system `llvm-profdata` is never used.
4. Build the requested binaries with `-Cprofile-use`.

Scope:

- **Release tarballs** (`release.yml` `build`): linux-x64, linux-arm64 and
  macos-arm64 are PGO-built on their native runners. **macos-x64** is
  cross-compiled on an arm64 runner, which cannot run the instrumented binary,
  so it is built without PGO and emits a `::warning::`. It is never dropped:
  all four targets stay required.
- **Bench CI** (`bench.yml`): the measured binary is PGO-built the same way, so
  the series measures what users run.
- **Not in scope**: the npm/wasm package (no way to train it the same way), the
  CI test jobs and the batteries gate (they test semantics, and PGO changes
  only layout and inlining), and debug builds.

The training corpus excludes `benchmarks/` on purpose. A profile trained on the
measured files would flatter exactly the numbers used to judge mutsu's
performance, so the bench gain is the honest, held-out gain.

The switch steps every bench series once. It is recorded as data:

- a `build` column (`pgo`) on `bench-runners.tsv`, whose earlier rows are the
  plain build;
- a `+pgo` suffix on `bench-det-history.tsv`'s `toolchain`, the column that
  already names "what steps the codegen".

## Consequences

- Release and bench build time roughly doubles: two builds plus a training
  run. Locally (4 cores) training took 68 s and the profile-use build 1231 s,
  against ~700 s for the plain build. The job timeouts go from 30 to 75 min (release) and from 45 to 75 min
  (bench).
- Instruction counts in the deterministic series step at the switch (yaml-big
  stepped −8% with the `t/` profile, +43% with a benchmark-trained one), while
  wall time goes down. The det series' 2% alarm
  fires once at that commit, and the `toolchain` suffix names the cause.
- Hardening is untouched. PGO changes code layout and inlining only: no panic
  strategy, PIE, RELRO, stack-protector or linker change.
- A miscompile that depends on the profile is possible in principle, as with
  any optimizer input. The CI test jobs run the plain build, so the PGO binary
  is exercised by the batteries gate's own build only if that job also moves to
  PGO (see the open questions).
- The macos-x64 tarball is slower than the other three until it can be trained
  (e.g. under Rosetta 2) or built on an x86_64 runner.

## Alternatives

- **Source-level hot/cold splitting** (`#[cold]`, `#[inline(never)]`, breaking
  up the giant dispatch functions). This helps every build including debug and
  wasm, and is being worked separately under #19644. It complements PGO rather
  than replacing it: PGO's gain is the ceiling that layout work alone can reach.
- **Training on `benchmarks/`**: a larger measured gain, but self-flattering;
  rejected for the bench build. It remains an option for the release build
  only, if its numbers are never quoted as bench results.
- **BOLT**: not available in the rustup toolchain. It would add a post-link
  step and another tool to pin. Revisit after PGO lands.
- **Fat LTO / `codegen-units=1`**: measured −4% L1i misses for a ~35 min
  single-threaded link; not worth it here.

## Open questions (accepted with these open; to settle from the bench CI and the first release)

1. Which artifacts: release tarballs **and** bench, or only one of them?
2. Training corpus: a sample of `t/` (unit-test-shaped, broad, many
   cold paths), a curated workload set, or the ecosystem sweep's
   distributions? Is the 1-in-8 sample the right size for the build-time
   budget?
3. Should the batteries gate (and the release smoke tests) run the PGO binary
   it ships rather than a plain build?
4. How should the bench-trend dashboard draw the switch? The step is recorded
   in the data, but `scripts/bench-visualize.py` currently marks only reference
   version changes.
5. `bench-hash` measured +13% under the `t/`-trained profile on a noisy 4-core
   box. Re-measure it on the bench CI before accepting; a real regression
   would argue for a broader corpus.
