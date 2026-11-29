# ADR-19198: jemalloc is the global allocator for Rust allocations

- **Status**: Accepted (maintainer decision 2026-11-29, recorded on [#19677](https://github.com/tokuhirom/mutsu/pull/19677#issuecomment-7263710008))
- **Deciders**: maintainer (via orchestrator chat, 2026-11-29), Claude
- **Context**: [#19198](https://github.com/tokuhirom/mutsu/issues/19198) (carrier, the jemalloc
  preload measurements and the close condition), [#15235](https://github.com/tokuhirom/mutsu/issues/15235)
  (the earlier negative mimalloc result), `docs/rakupp-gap-survey.md` (cross-cutting cause 3:
  malloc), [#19537](https://github.com/tokuhirom/mutsu/issues/19537) (bench-class: ~220 Ir of
  malloc + free per constructed object). Constrained by `docs/security.md` and AGENTS.md's rule
  against weakening a security protection without the maintainer's approval.

## 1. Context

glibc's `malloc`, `free`, `_int_malloc`, `_int_free` and `malloc_consolidate` are among the top
exclusive symbols on every allocation-heavy benchmark row: 10-20% of instructions, ~25% on
`bench-regex-split-subst`. On bench-class, constructing one object and dropping the previous one
costs about 220 Ir in the allocator alone (malloc ~45 + `__rdl_alloc` ~55, free ~40 +
`_int_free` ~70). The interpreter runs on a spawned thread, so glibc serves it from a non-main
arena.

Earlier evidence pointed two ways:

- An `LD_PRELOAD` of jemalloc made the allocation-heavy rows 5-15% faster (#19198), but
  startup-bound rows 7-11% slower once the allocation counts had been cut (#19201).
- mimalloc as `#[global_allocator]` gave +1.6% instructions, flat wall time and +59% RSS on
  ML::TriesWithFrequencies' trie-create (#15235).

A preload replaces malloc for every caller in the process; `#[global_allocator]` replaces it for
Rust code only and initialises lazily, so neither result decided the question. The allocation
*counts* are reduced separately (#19201, #7549, the encode work); this ADR is about the cost of
each call.

## 2. Measurements

`main` at `36ea0411`, release builds that differ only in the global allocator, 4-core remote
container, JIT on (the default). Wall time is the median `bench-section-seconds` of 15
interleaved runs; this box's run-to-run noise is about ±10%, so the callgrind column, which is
deterministic, is the one to compare to a tenth of a percent. Ir is per warm workload:
(`NW=2` − `NW=0`) / 2 with a warm precompilation cache.

| row | glibc → jemalloc, wall | glibc → jemalloc, Ir | glibc → mimalloc, Ir |
|---|---:|---:|---:|
| bench-class@section | −10.3% | −1.7% | −2.3% |
| bench-json-fast-encode@section | −13.5% | −4.2% | −4.2% |
| bench-json-fast@section | −1.5% | −4.7% | −4.7% |

With `--enable-opt-safety-checks` (§3.5), a second session of 15 interleaved runs measured
glibc → jemalloc and glibc → jemalloc + checks: bench-class −7.5% / −5.1% wall and −1.7% / −1.3%
Ir; encode −11.7% / −10.5% wall and −4.2% / −3.6% Ir; json-fast −11.5% / −11.9% wall and
−4.6% / −4.2% Ir. The wall difference between the two jemalloc builds is within noise.

Wall time falls by more than Ir because jemalloc's size-class slabs keep same-sized objects
together (fewer cache and TLB misses). The startup and memory costs separate the two allocators:

| | glibc | jemalloc | mimalloc |
|---|---:|---:|---:|
| bench-startup wall, median of 60 | 5.87 ms | 5.98 ms (+1.8%, within noise) | 9.21 ms (+43%) |
| peak RSS, empty program | 26.2 MB | 26.5 MB | 38.6 MB |
| peak RSS, bench-json-fast-encode | 72.4 MB | 75.2 MB | 93.4 MB |

mimalloc reserves and commits its arenas eagerly; that is the startup and RSS cost, and it agrees
with #15235's +59% RSS. jemalloc's startup cost is in the noise as a global allocator. The +10%
seen with the preload came from replacing the dynamic loader's and libc's own allocations too.

## 3. Decision

1. **The `mutsu` binary installs jemalloc as `#[global_allocator]`** (in `src/main.rs`, not the
   library: the allocator is the program's choice, the crate's own tests install their own, and
   an embedder keeps its allocator). It comes from the `tikv-jemallocator` crate, behind a
   `jemalloc` cargo feature that is on by default and is separate from `native`:
   - `--no-default-features --features native,jit` builds a glibc-malloc binary for an A/B;
   - the Miri job (`--no-default-features --features native`) never compiles C;
   - the dependency is target-specific (`cfg(not(target_arch = "wasm32"))`), and the wasm32
     build keeps Rust's default allocator;
   - the measurement-only `alloc-stats` feature keeps its counting allocator over `System`.
     An allocation count does not depend on which allocator serves it.
2. **jemalloc's symbols stay `_rjem_`-prefixed** (the crate's default on Linux; macOS always
   prefixes). C libraries, NativeCall callees and the dynamic loader keep the platform malloc,
   so no C code ever sees a jemalloc pointer through `malloc`/`free`.
3. **Memory whose ownership passes to C is allocated with `libc::malloc`**:
   `explicitly-manage`'s buffers and a `Str` returned from a callback. The NativeCall contract
   lets C `free()` them, which is only valid for a C-heap buffer. Rakudo's MoarVM allocates
   both with the C `malloc` as well. Every other buffer NativeCall passes to C (a `Str`
   argument, `CArray` and `CStruct` storage, `Buf` bytes) is owned by the Raku object and freed
   by mutsu, so C must not free it under either allocator.
4. **jemalloc's page size is pinned per target**, because a jemalloc built for a smaller page than
   the running kernel's aborts at its first allocation. aarch64 Linux uses 64K
   (`--with-lg-page=16`, valid on 4K, 16K and 64K kernels; rustc's own aarch64 Linux dist
   build does the same), and aarch64 macOS uses 16K. Both are set in `.cargo/config.toml` as
   target-prefixed `JEMALLOC_SYS_WITH_LG_PAGE` variables. x86_64 keeps 4K.
5. **jemalloc is built with `--enable-opt-safety-checks`** (`-DJEMALLOC_OPT_SAFETY_CHECKS`
   through target-prefixed `CPPFLAGS` in `.cargo/config.toml`). It aborts on a free whose size
   class disagrees with the allocation's (Rust always frees with its `Layout`), on a double free
   (at once for a large block, at least 16 KiB; at the thread-cache flush for a small one), and
   on slab-metadata mismatches. It costs 0.4-0.6 percentage points of the Ir gain (§2).
6. **`scripts/bench-det.sh` counts the `_rjem_` entry points** alongside libc's, so the
   allocations column keeps its meaning. On bench-class it counted 101,200 calls under glibc and
   100,899 under jemalloc.

## 4. Consequences

- **Security (needs the maintainer's approval).** No hardening flag changes: PIE, RELRO, stack
  protectors and the panic strategy are untouched, and jemalloc's C is compiled with the
  toolchain's default flags. What changes is the allocator's own integrity checking for Rust
  allocations. glibc detects some heap corruption at `free` (safe-linking of tcache and fastbin
  pointers, double-free detection by the tcache key, chunk-size sanity checks) and aborts.
  jemalloc with `--enable-opt-safety-checks` (§3.5) catches size mismatches and double frees,
  the latter later than glibc for small blocks. It has nothing like safe-linking, though its free
  lists are not stored inside freed blocks, so that corruption shape differs. A heap-corrupting
  bug in mutsu's `unsafe` code is somewhat less likely to abort. `docs/security.md` requires memory safety
  without depending on the allocator to catch violations, so this is a loss of defence in depth,
  not of a guarantee. The maintainer approved this trade-off before the change landed (AGENTS.md's
  security rule).
- **Supply chain.** `tikv-jemallocator` and `tikv-jemalloc-sys` are maintained by the TiKV
  project. `tikv-jemalloc-sys` vendors jemalloc 5.3.1's C source and builds it with `cc` and
  `make` from a build script. Their only other dependency is `libc` (`cc` at build time); both
  were already in the graph.
- **Build.** Building needs `make` and a C compiler on every native target. Those are already
  present on the CI runners (ubuntu-24.04 and 24.04-arm, macos-26), in the Docker builder
  (`rust:bookworm`), and wherever `cc` builds `libffi`. The C build adds about a minute to a
  clean build and is cached after that.
- **Targets.** x86_64 and aarch64 Linux and aarch64 macOS build natively. x86_64 macOS is
  cross-built on an arm64 runner; `tikv-jemalloc-sys` passes `--host` to configure for that.
  A `release.yml` dispatch built all four before this was Accepted (#19677).
- **RSS.** About +0.3 MB at startup and +4% on encode. That is well within #19198's budget
  (+15%).
- **Sanitizers.** ASan and Valgrind's memcheck see only allocations that go through `malloc`.
  An ASan or memcheck investigation builds the glibc binary
  (`--no-default-features --features native,jit`); `docs/security.md`'s tooling table says so.
- **A/B is still possible.** `--no-default-features --features native,jit` builds a glibc binary,
  so a later regression can be bisected to the allocator.

## 5. Alternatives considered

- **mimalloc as `#[global_allocator]`.** Its Ir gain is the same as jemalloc's, but it costs
  +43% startup and +12 MB RSS at startup (+59% RSS on #15235's workload). Rejected.
- **A per-type freelist or pool for GC nodes.** `Gc<T>` is backed by `Arc`, and an `Arc` with a
  custom allocator (`Arc::new_in`) is nightly-only. A pool would mean replacing the `Arc` under
  `Gc` with a hand-written refcounted node: weak handles, the unsizing coercion to
  `GcBox<dyn Trace>` and cross-thread drops are all affected. It would win only on GC nodes, while
  the profile shows the allocations spread over strings, `Vec`s and hash tables as much as nodes.
  A general size-class allocator with thread caches is what jemalloc already is.
- **Tuning glibc.** `glibc.malloc.tcache_count` and the arena settings are only readable from
  `GLIBC_TUNABLES` at process start, which the binary cannot set for itself without re-executing.
  `mallopt` reaches neither.
- **Building the instance inside its GC node.** This is a separate, larger lever: fewer moves
  and one allocation per object. It is complementary to a cheaper allocator, not a replacement,
  and it belongs to ADR-19510's flat-layout work.
- **Unprefixed jemalloc (replacing `malloc` for C too).** This would match the preload's wider
  gain, but it would mean the binary's own `malloc` serves every C library, which is what made
  startup slower under the preload. It is also unsupported on macOS.

## 6. Open questions

- `narenas:1` measured −5.7% on bench-startup (wall time, 60 runs). The cost is contention on one
  arena between Raku threads. Thread caches absorb most of it, but it is not measured here. Left at
  jemalloc's default (4 arenas per CPU) until a threaded row is measured.
- #15235's trie-create workload must not regress (#19198's close condition). It is measured in the
  PR.
