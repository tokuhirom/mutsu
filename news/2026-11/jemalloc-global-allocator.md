# jemalloc serves mutsu's Rust allocations

The `mutsu` binary now installs jemalloc as its `#[global_allocator]`
(ADR-19198). glibc's `malloc`/`free` had been 5-20% of instructions on the
allocation-heavy benchmark rows. Constructing one object and dropping the
previous one cost about 220 instructions in the allocator alone on
bench-class.

Measured against glibc on the JIT-on rows (median `@section` of 15 interleaved
runs on a 4-core container, and callgrind Ir per warm workload):

| row | wall | Ir |
|---|---:|---:|
| bench-class | −5% | −1.3% |
| bench-json-fast-encode | −10% | −3.6% |
| bench-json-fast | −12% | −4.2% |

Wall time falls by more than the instruction count because jemalloc's
size-class slabs keep same-sized objects together. Startup and RSS are in the
noise. mimalloc, tried the same way, matched the instruction gain but cost
+43% startup and +12 MB RSS; that agrees with the negative result in #15235.

Details:

- jemalloc is built with `--enable-opt-safety-checks`. A free with the wrong
  size class or a double free still aborts, at about 0.5% of instructions.
- The allocator is the binary's choice (`src/main.rs`), behind the
  default-on `jemalloc` feature. The library's tests, the wasm32 build, Miri
  and the `alloc-stats` measurement build keep their own allocator.
- jemalloc's symbols are `_rjem_`-prefixed, so C libraries keep the platform
  `malloc`. Memory NativeCall hands to C to `free()` already comes from
  `libc::malloc` (#19668).
- `--no-default-features --features native,jit` builds the glibc binary. Use
  it for ASan or Valgrind memcheck, which see only `malloc`.
- `scripts/bench-det.sh` also counts the `_rjem_` entry points, so its
  allocation column means the same as before.
- jemalloc's page size is pinned: 64K for aarch64 Linux and 16K for Apple
  Silicon.
