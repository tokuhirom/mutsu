# Why mutsu trails Raku++ on some bench rows (survey, 2026-11-25)

The bench dashboard's **ratio vs rakupp** metric puts mutsu behind
[Raku++](https://github.com/ash/rakupp) (`rakupp`, an independent C++ implementation) on 18
rows. This document records what each gap is made of, which open issues already cover each
part, and which parts no issue covers yet. It is a survey: every number below was measured once,
on the box described under [Setup](#setup), and should be re-measured before a fix is designed
on it.

## Verdict

- **The JSON rows are not engine against engine.** rakupp does not run JSON::Fast's Raku code.
  It answers `JSON::Fast::from-json` with its own C++ parser. The dashboard now says so on those
  cards (#19195). Read **ratio vs rakudo** for JSON::Fast.
- On every other row rakupp runs the same Raku code as mutsu. Three costs apply to all of them:
  1. **Startup is ~3 ms slower.** This is kernel time, not instructions: mutsu takes 4x the page
     faults because it touches ~28 MB of its own machine code to run an empty program.
  2. **Instructions run slower.** On ctor, word-count, regex-match and regex-split-subst mutsu
     retires about as many instructions as rakupp, or fewer, and is still slower: more I-cache,
     D-cache and branch misses.
  3. **malloc is a large share of the time.** Preloading jemalloc in place of glibc malloc makes
     those rows 5-15% faster.
- On top of these, a few rows have a cost of their own: module load (`use Test`, `use YAMLish`),
  one-time grammar analysis, and bless/TWEAK in `bench-ctor`.
- Three of these causes had no issue when this survey was written. They are now filed as
  #19197 (startup page faults), #19198 (the allocator) and #19199 (the regex rows' cache-miss
  profile, a sub-issue of #15737). Everything else was already tracked
  ([issue map](#existing-issues)).
- The numbers below are from `13320ba6`. Where things stood a day later, after the first
  #19197 slices and the string-allocation work (#19201), is under
  [Re-measurement](#re-measurement-2026-11-26-main-5f44cb0d).

## Setup

- mutsu: `main` at `13320ba6`, `cargo build --release`, and `--profile profiling` for valgrind.
  rustc 1.100.0. `MUTSU_JIT=off` (the plain series) unless stated.
- rakupp: v5.0.1, the release pinned in `.github/workflows/bench.yml` when this survey was made
  (bench moved to v5.9.0 on 2026-11-27; re-measure on it before designing a fix), Linux x86_64
  archive.
- Box: the 4-core remote container. Wall clock on it is noisy. Each timing below is the minimum
  or median of 5-15 runs, alternating the binaries where a comparison matters. Instruction counts
  come from `valgrind --tool=callgrind` and cache numbers from `--tool=cachegrind --cache-sim=yes
  --branch-sim=yes`. User and system time and page faults come from `wait4` rusage.
- CI figures are from `bench-history.tsv` on `bench-data`, at commit `13320ba6`.

## The rows (CI, `13320ba6`, interpreter series)

> **Reading rule (2026-11-28):** ratios against rakudo and rakupp are read on the JIT-on rows
> (`@section+jit` / `+jit`) only. This survey was taken on the JIT-off (interpreter) series, so
> its ratios overstate the gap the shipped binary has; a JIT-off row is never a perf gap. Re-read
> a row on its `+jit` series (`docs/benchmarks.md`) before designing a fix from it.

| benchmark | mutsu | rakudo | rakupp | vs rakudo | vs rakupp |
|---|---:|---:|---:|---:|---:|
| bench-json-fast-spdx@section | 0.0374 | 0.0310 | 0.0022 | 1.21 | 17.00 |
| bench-json-fast | 0.1027 | 0.2705 | 0.0154 | 0.38 | 6.67 |
| bench-json-fast-spdx | 0.0961 | 0.3447 | 0.0311 | 0.28 | 3.09 |
| bench-grammar-parse-deep | 0.0129 | 0.3177 | 0.0075 | 0.04 | 1.72 |
| bench-ctor | 0.2397 | 0.3610 | 0.1541 | 0.66 | 1.56 |
| bench-startup | 0.0077 | 0.1373 | 0.0050 | 0.06 | 1.54 |
| bench-yaml-parse-big | 0.1304 | 0.3498 | 0.0857 | 0.37 | 1.52 |
| bench-yaml-parse-big@section | 0.0302 | 0.0185 | 0.0200 | 1.63 | 1.51 |
| bench-grammar-parse | 0.0125 | 0.2427 | 0.0085 | 0.05 | 1.47 |
| string-concat | 0.0092 | 0.1527 | 0.0072 | 0.06 | 1.28 |
| bench-regex-capture | 0.1554 | 1.6068 | 0.1292 | 0.10 | 1.20 |
| bench-ripemd-rounds | 0.0583 | 0.3261 | 0.0494 | 0.18 | 1.18 |
| bench-regex-match | 0.1148 | 1.1479 | 0.0993 | 0.10 | 1.16 |
| bench-regex-capture@section | 0.0451 | 0.4321 | 0.0398 | 0.10 | 1.13 |
| bench-regex-split-subst | 0.1395 | 0.5294 | 0.1289 | 0.26 | 1.08 |
| bench-regex-match@section | 0.0312 | 0.2871 | 0.0299 | 0.11 | 1.04 |
| word-count | 0.0817 | 0.2337 | 0.0806 | 0.35 | 1.01 |
| bench-regex-assertion | 0.0737 | 0.8159 | 0.0730 | 0.09 | 1.01 |

Times are seconds. Every row below 1.08 is within the wall-clock series' noise (16-33%
commit-to-commit, see [benchmarks.md](benchmarks.md)).

## What rakupp actually runs

A `die` placed at the top of a module routine shows whether rakupp executes the Raku source:

| module | rakupp runs its Raku code? | evidence |
|---|---|---|
| JSON::Fast (`modules/JSON-Fast`) | **no** | a `die` at the top of `from-json` never fires, under both `from-json(...)` and `JSON::Fast::from-json(...)`, and the call still returns parsed data. `librakupp.so` contains `rakupp-from-json`, `&JSON::Fast::` and `JSON::Native`. |
| YAMLish (`modules/YAMLish`) | yes | a `die` at the top of `load-yaml` fires under rakupp exactly as under mutsu |
| Test | built in | rakupp lists the Test API as a built-in. `use Test;` adds nothing measurable to its startup, against ~12 ms on mutsu with a warm precomp cache. |

The rakupp binary is a non-PIE executable (`EXEC`, loaded at the fixed address `0x400000`, 24 MB,
no `R_X86_64_RELATIVE` relocations). Its own runtime (`librakupp`) is linked in statically, and
libc, libm, libpthread and libdl are dynamic. mutsu is an 85 MB PIE with ~80k relative
relocations.

## Cross-cutting cause 1: startup page faults

`bench-startup` (`say "hello"`) and an empty program:

| | instructions | user | sys | minor faults | RSS |
|---|---:|---:|---:|---:|---:|
| mutsu, empty program | 7.7M | ~2.2 ms | ~2.7 ms | ~1,200 | 29-37 MB |
| rakupp, empty program | 8.1M | ~2.4 ms | ~0.9 ms | ~300 | 8-9 MB |
| `mutsu --help` (no interpreter) | - | ~1.5 ms | ~0.6 ms | ~540 | 8 MB |

The instruction counts are the same. The difference is kernel time spent on page faults.
`/proc/<pid>/smaps` of mutsu idling in `sleep 1`:

| mapping of `target/release/mutsu` | RSS |
|---|---:|
| `r-xp` (text, ~48 MB mapped) | 27.9 MB |
| `r--p` (rodata and headers) | 4.3 MB |
| `r--p` (`.data.rel.ro` after relocation) | 1.5 MB |
| `rw-p` | 0.2 MB |

rakupp's whole binary is 6.4 MB resident. Initialising the interpreter
(`Interpreter::new`, of which `build_builtin_registry` is 48% of startup instructions) runs code
spread across most of the text segment. Each fault maps up to 16 already-cached pages
(fault-around), so ~650 extra faults are enough to bring in ~28 MB.

What this does to the rows: it is ~3-4 ms per process. That is most of the gap on
`bench-startup` and `string-concat` (string-concat itself runs *fewer* instructions on mutsu: 24.4M
against rakupp's 27.9M), and about half of it on the two grammar rows.

Startup instructions are already watched: #18956 doubled them and was fixed, and #17504 is open.
Startup *page faults* are not tracked by any issue. The deterministic series cannot see them,
and the wall-clock series cannot separate them from noise.

Possible levers: build less of the registry eagerly; group start-up code with linker
ordering (`-Z` function-sections ordering or BOLT). [pgo-experiment.md](pgo-experiment.md)
measured PGO on a hot loop, not on startup layout, and does not cover this.

**Update (#19197, first slice): start-up code is now grouped.** `build.rs` passes
an lld `INSERT BEFORE .text` script to the link of the `mutsu` binary (made from
`linker/startup-text.list` since 2026-12-27; the shipped builds also gather what short scripts run).
The script lists the ~1,700 functions start-up executes as hash-free section patterns, and
`scripts/gen-startup-layout.py` regenerates it from callgrind traces. On a CI-style release build
(non-incremental), `bench-startup` under `MUTSU_JIT=off` went from ~1,396 to ~1,217 minor
faults, and the resident text went from 27.4 MB to 8.8 MB. Over 2x40 interleaved runs, median
wall time fell 5-7%. The rest of the faults are not code. Here is where they go, measured with
`/proc/<pid>/stat` at `main` and at `exit_group` under gdb:

| phase | minor faults | main cause |
|---|---:|---|
| `execve` | ~143 | the kernel loading the binary |
| dynamic loader, before `main` | ~470 | ~80k `R_X86_64_RELATIVE` relocations dirty ~396 pages of `.data.rel.ro` (one copy-on-write fault each) |
| `main` to exit | ~555 | the interpreter thread's malloc arena (~1 MB anonymous memory, one fault per page), `.rodata`, `.rela.dyn` and the remaining text |

The two large items left both come from data, not layout. One is the relocations: a non-PIE
link would remove them, but it lowers ASLR and needs the maintainer's approval (see AGENTS.md
and #11158). The other is heap pages first touched during start-up.

**Update (#19197, second slice): one heap item is gone.** `build_builtin_registry` used to build a
scratch class table of ~570 KB: 1,024 inline buckets of ~530-byte `ClassDef`s. It now inserts
each class straight into the registry's sharded table. Faults went from ~1,225 to ~1,107, and
median wall time fell 5-8%. At the new heap peak (massif, `bench-startup`), these items remain:

| allocation | bytes | faulted in? |
|---|---:|---|
| two crash-report signal stacks | 512 KB | no: `mmap`ed and never touched |
| the registry's `ClassDef`s (~450 × ~530 B) | 238 KB | yes |
| ~1,000 small allocation sites | ~325 KB | yes |
| hash-table buckets of other registry tables | ~220 KB | yes |
| `Symbol`'s id → string chunk (4,096 × 24 B) | 98 KB | yes |

`.data.rel.ro` is 1.45 MB, and its relocations are why its pages are copied. Named symbols
cover 724 KB of it, of which 572 KB is anonymous constants. The unnamed rest is mostly vtables.
No single table dominates.

**Update (#19197, fifth slice, 2026-12-27): the method table and the symbol chunk are gone from
both lists.** The table's rows had grown to 225 KB of `.data.rel.ro`, 56 bytes each with up to
three pointers. A row now holds indices only, and the function pointers sit in one array per kind
of handler (33 KB). `Symbol`'s chunks are 512 ids instead of 4,096. `say "hello"` takes 800 minor
faults instead of 879, and 6.2 ms instead of 6.3 ms on a machine where the same program as a
non-PIE takes 5.1 ms with 503. What is left in `.data.rel.ro` (1.3 MB) is 9,700 small constants,
vtables, and about 360 KB of panic locations.

## Cross-cutting cause 2: instruction speed

Instructions, whole run, both interpreters under callgrind:

| benchmark | mutsu | rakupp | mutsu user time | rakupp user time |
|---|---:|---:|---:|---:|
| bench-ctor | 1.23G | 1.26G | 234 ms | 167 ms |
| word-count | 846M | 786M | 95 ms | 88 ms |
| bench-regex-match | 969M | 1,138M | 123 ms | 110 ms |
| bench-regex-split-subst | 1,323M | 1,565M | 209 ms | 139 ms |
| bench-yaml-parse-big | 876M | 489M | 130 ms | 83 ms |
| bench-ripemd-rounds | 602M | 423M | 61 ms | 46 ms |

cachegrind, same runs:

| | regex-match mutsu | regex-match rakupp | split-subst mutsu | split-subst rakupp |
|---|---:|---:|---:|---:|
| I1 misses | 41.1M | 22.5M | 7.7M | 0.06M |
| D1 misses | 4.3M | 1.8M | 8.2M | 4.6M |
| LL data misses | 159k | 15k | 591k | 568k |
| conditional mispredicts | 7.4M | 5.5M | 4.4M | 1.5M |
| indirect mispredicts | 4.1M | 2.9M | 0.3M | 4.5M |

On the first four rows mutsu loses at equal instruction counts. The I-cache and D-cache miss
counts and the mispredicts are where the time goes. This is the instruction-speed half of
#15737 (measured there on AttrX::Mooish: ~1.6 Ir/ns, 2.8% I1 miss rate, 13% branch mispredicts),
now seen on the plain benchmark rows as well. #8819 (instructions per opcode) is the other half
and matters on the rows where mutsu also runs more instructions (yaml, ripemd).

## Cross-cutting cause 3: malloc

glibc's `_int_malloc`, `_int_free`, `malloc`, `free` and `malloc_consolidate` are the top
exclusive symbols on every one of these rows (about 10-20% of instructions; ~25% on
split-subst). Preloading jemalloc (`LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libjemalloc.so.2`)
gave these medians of 15 alternating runs:

| benchmark | glibc | jemalloc | change | RSS |
|---|---:|---:|---:|---|
| bench-regex-split-subst | 273.7 ms | 231.6 ms | -15.4% | 67.6 → 72.5 MB |
| bench-yaml-parse-big | 162.3 ms | 143.4 ms | -11.7% | 56.3 → 59.0 MB |
| word-count | 116.4 ms | 104.3 ms | -10.4% | 39.0 → 41.5 MB |
| bench-regex-match | 159.8 ms | 150.1 ms | -6.1% | 48.0 → 50.7 MB |
| bench-ctor | 286.1 ms | 271.7 ms | -5.0% | 46.9 → 50.0 MB |
| bench-ripemd-rounds | 75.1 ms | 74.0 ms | -1.3% | 52.2 → 55.5 MB |
| bench-startup | 8.7 ms | 9.5 ms | +10% | 31.9 → 35.1 MB |

This differs from the negative result recorded in #15235. There, mimalloc as the binary's
`#[global_allocator]` gave +1.6% instructions, flat wall time and +59% RSS on ML::TriesWithFrequencies.
The two experiments differ in three ways: a different allocator, a different way of installing it
(a preload replaces glibc malloc for every caller, including C code; `#[global_allocator]` replaces
it only for Rust code), and a different workload. The rows above allocate many short-lived small
blocks, and on them the gain held over 15 alternating runs. An allocator change should be judged
on these rows *and* on #15235's workload. Note that `src/lib.rs` already installs a counting
`#[global_allocator]` for `alloc_stats`, which a real allocator would have to wrap.

The same preload measured a day later, after #19201 had cut the allocation count, splits in two.
Rows dominated by startup now get 7-11% *slower*, and the allocation-heavy rows gain about half
of what they did. See [Re-measurement](#re-measurement-2026-11-26-main-5f44cb0d).

**Decision (2026-11-29, ADR-19198).** #19198 measured jemalloc as a real `#[global_allocator]`
on the JIT-on rows. It leaves startup in the noise (+1.8%, 60 runs), unlike the preload, which
also replaced the loader's and libc's own allocations. With `--enable-opt-safety-checks` it made
bench-class −5% wall (−1.3% Ir), bench-json-fast-encode −10% (−3.6% Ir) and bench-json-fast
−12% (−4.2% Ir). mimalloc as `#[global_allocator]` matched the Ir gain but cost +43% startup and
+12 MB RSS. The `mutsu` binary now uses jemalloc. The numbers are in ADR-19198 §2.

## Row-specific costs

### bench-grammar-parse, bench-grammar-parse-deep

A ~150-250 character document, parsed once or three times. Whole-run instructions:

| | mutsu | rakupp |
|---|---:|---:|
| bench-grammar-parse-deep | 25.8M | 15.5M |
| bench-grammar-parse | 24.4M | 18.7M |

mutsu's -deep run breaks down as: interpreter construction 7.4M, parsing the program 5.1M,
`grammar_parse` 5.0M (of which the LTM NFA build `NfaBuilder::build_proto` is 1.6M), and
dynamic loading 1.5M. Everything except the match itself is one-time work. A 156-character
input cannot amortise it, so these rows measure startup plus first-parse cost. Covered by
#17640 (first-parse rule analysis), #10952 (closed; it already noted that startup counts double
on this row), and cause 1 above.

### bench-yaml-parse-big

- `use YAMLish` is ~27 ms on mutsu with a warm precomp cache, against ~10 ms on rakupp
  (`use lib` of the vendored YAMLish and MIME-Base64, nothing else).
- The timed section is ~1.3x rakupp (CI: 30.2 ms against 20.0 ms).
- About 40% of the parse is malloc. The action methods are ordinary Raku method calls.

Covered by #12917 (this exact row, "~5x rakudo and Raku++", architecture-level) and #7576.
Module load: #12026, #18012.

### bench-ripemd-rounds

`use Test` costs ~12 ms on mutsu even with a warm precomp cache. rakupp's Test is built in. The
timed section itself is *faster* on mutsu (45 ms against 50 ms locally). Covered by #11756 and
#12026 (load cost) and #7565 (the tax `use Test` puts on hot loops).

**Update against rakupp v5.9.0 (2026-11-29).** v5.9.0 runs the timed section ~3.4x faster than
mutsu (`@section+jit` 31.4 ms against 9.3 ms on the bench CI), so the section is now the gap,
not the load. Callgrind (main 3f3eae13, warm cache): the 3,200 reduce steps cost ~320M Ir, about
100k Ir per step. The JIT is not a factor (on and off time the same), and 32-bit mask, shift and
rotate arithmetic is a small share. The step splits into:

| part | Ir per step | status |
|---|---:|---|
| general closure entry of the reduce lambda (env overlay inserts and lookups, frames, writeback) | ~25-30k | #19686: needs a light entry for closures whose body makes calls |
| `$A[k]` on the itemized-List parameter, 5 per step, through the general subscript path | ~11.5k | fixed: `plain_positional_read` admits `ItemList` |
| raw `$A[k]` elements of the returned tuple, 3 per step | ~3k | fixed: `raw_list_elem` answers an Int on a List before the receiver probes |
| `rotl` calls, the `$A[1..3]` slice and its slip, `@words[@r[$j]]` | rest | #19686 |

The two fixes take the whole program from 390.4M to 360.2M Ir (the timed section ~-9.5%).

### bench-ctor

Same instruction count as rakupp (1.23G against 1.26G), so this row is causes 2 and 3. Inside
mutsu, `dispatch_bless` is 48% of instructions: construction-phase steps 36%, mostly the two
TWEAKs. `release_nested` (dropping nested values) is 11%. Covered by #9291 and #18356
(attribute access and slots in method bodies) and #7549 (hash key allocation).

### Regex rows (match, capture, split-subst, assertion)

Timed sections, local minimum of 5 runs: regex-match 49 ms against rakupp's 57 ms (mutsu
faster), regex-assertion 30 against 27, regex-capture 69 against 55, regex-split-subst 66 against
46. The whole-script gaps are startup plus causes 2 and 3. split-subst's RSS is 70 MB against
34 MB. It builds a `Vec<char>` of each subject once per call (the #8247 design, ~5% of
instructions), and the result assembly makes ~1.15M small deallocations. No open issue covers
the cache and allocation profile of these rows.

### word-count

Within noise: 846M against 786M instructions, 95 ms against 88 ms user time. The CI gap (1.01)
is startup.

## Existing issues

| part of the gap | rows | issue(s) |
|---|---|---|
| JSON::Fast compared with a native parser | json-fast* | dashboard note #19195; real target is #8673 (vs rakudo) |
| Instructions per opcode | yaml, ripemd, all | #8819 |
| Instruction speed (I-cache, branches) | ctor, regex*, word-count | #15737; #19199 for the regex rows |
| Startup instructions | all | #17504 (open), #18956 (fixed) |
| Startup page faults | all | #19197 |
| `use Test` load and tax | ripemd | #11756, #12026, #7565 |
| Module load re-runs BEGIN and traits | yaml (load) | #18012 |
| Grammar first-parse analysis | grammar-parse* | #17640 |
| YAMLish parse and actions | yaml | #12917, #7576 |
| Attribute access and slots | ctor | #9291, #18356 |
| Hash-key allocation | ctor, word-count | #7549 |
| Allocator choice | all | #19198; #15235 records one negative mimalloc result |

## Filed from this survey

These three had no issue when the survey was written. Each issue carries its own close
condition.

1. **Startup page faults**: #19197. ~28 MB of text touched by `Interpreter::new`, ~3 ms of
   system time per process. Goal: `bench-startup` at or under 1.10x rakupp.
2. **Global allocator on the allocation-heavy rows**: #19198. Re-run the jemalloc preload above
   as a real `#[global_allocator]` (jemalloc and mimalloc), keeping the counting wrapper, on
   these rows and on #15235's workload. Decide on wall time and RSS together.
3. **The cache and mispredict profile of the regex rows**: #19199, a sub-issue of #15737.
   Goal: `bench-regex-capture@section` at or under 1.00x rakupp.

## Re-measurement (2026-11-26, `main` `5f44cb0d`)

What changed since `13320ba6`:

- **#19197 slices**: start-up text grouped by a linker script (#19203), the scratch built-in
  class table removed (#19204), and `%*ENV` built on its first lookup (#19225).
- **#19201**: `.split` pieces share the invocant's buffer (#19202, #19207), and so do `comb`,
  `lines`, `words`, `substr` and an ASCII subject's Match text (#19213). The same work
  stopped a `for … -> $x` loop from building a `String` key per iteration.

### bench-det (CI, deterministic)

`bench-det-history.tsv`, interpreter series, `f03eae22` (2026-11-25) → `5815153c` (2026-11-26):

| benchmark | instructions | allocations |
|---|---:|---:|
| bench-startup | 7.51M → 5.38M (-28%) | 9,899 → 6,682 (-32%) |
| string-concat | -8.8% | -30% |
| bench-grammar-parse | -12% | -16% |
| bench-grammar-parse-deep | -7.6% | -13% |
| word-count | -14% | 768,041 → 339,829 (-56%) |
| bench-regex-split-subst | -10% | -26% |
| regex-match, regex-capture, ctor, yaml-parse-big, ripemd-rounds, json-fast-spdx | within ±2% | within ±3% |

The wall-clock series lagged: its newest row was `afd0efb7`, which predates #19213 and #19225.

### Local wall clock, page faults and the jemalloc preload

Release build of `5f44cb0d` and rakupp v5.0.1, `MUTSU_JIT=off`. Each figure is the median of 11
interleaved runs, timed as user + sys from `wait4`, on the noisy 4-core container (read every
ratio as ±10%).

| benchmark | mutsu | rakupp | vs rakupp | minor faults (mutsu / rakupp) | jemalloc preload |
|---|---:|---:|---:|---:|---:|
| empty program | 6.0 ms | 4.1 ms | 1.44 | 1,000 / 469 | +7% |
| bench-startup | 5.8 ms | 4.4 ms | 1.30 | 1,033 / 512 | +11% |
| string-concat | 7.8 ms | 6.5 ms | 1.19 | 1,226 / 567 | +11% |
| bench-grammar-parse | 11.3 ms | 7.1 ms | 1.59 | 1,667 / 761 | +3% |
| bench-grammar-parse-deep | 13.6 ms | 7.1 ms | 1.92 | 1,727 / 753 | +11% |
| word-count | 100.7 ms | 101.5 ms | **0.99** | | -6% |
| bench-regex-split-subst | 221 ms | 162 ms | 1.36 | | -8% |
| bench-regex-match | 157 ms | 124 ms | 1.27 | | -5% |
| bench-regex-capture | 241 ms | 171 ms | 1.41 | | -6% |
| bench-ctor | 290 ms | 188 ms | 1.54 | | -14% |
| bench-yaml-parse-big | 153 ms | 106 ms | 1.45 | | -6% |
| bench-ripemd-rounds | 80 ms | 58 ms | 1.38 | | -9% |

Measured this way, rakupp takes ~470 faults for an empty program, not the ~300 quoted in
cause 1. mutsu's count fell from ~1,200-1,400 to ~1,000, so the gap is now about 2x rather than
4x.

What this says:

- **Startup (#19197)** is still ~1.3-1.4x rakupp, and mutsu still takes twice the faults. The
  breakdown under cause 1 names what is left: ~400 copy-on-write faults from the PIE's
  relocations, which only a non-PIE link removes (#11158, needs the maintainer), and heap pages
  first touched during start-up (ADR-19206 targets the built-in registry).
- **How much of startup is the PIE?** The same source (`ef5fd793`, no `src/` change since
  `5f44cb0d`) linked as a non-PIE executable (`cargo rustc --release --bin mutsu -- -C
  relocation-model=static`: `EXEC`, no relative relocations) against the normal PIE build. Each
  figure is the median of 21 interleaved runs:

  | benchmark | PIE | non-PIE | rakupp | vs rakupp, PIE → non-PIE |
  |---|---:|---:|---:|---|
  | empty program | 6.13 ms, 1,086 faults | 5.22 ms, 697 | 4.74 ms, 534 | 1.29 → 1.10 |
  | bench-startup | 7.08 ms, 1,123 | 5.48 ms, 727 | 4.96 ms, 576 | 1.43 → 1.10 |
  | string-concat | 9.69 ms, 1,340 | 8.54 ms, 918 | 7.57 ms, 633 | 1.28 → 1.13 |
  | bench-grammar-parse | 16.27 ms | 14.98 ms | 9.80 ms | 1.66 → 1.53 |
  | bench-grammar-parse-deep | 13.65 ms | 12.80 ms | 6.96 ms | 1.96 → 1.84 |

  On the startup-bound rows the link mode is about three quarters of the gap: non-PIE leaves
  mutsu ~1.1x rakupp. The grammar rows barely move, because their gap is first-parse work
  (#17640), not startup. The dashboard's **ratio vs rakupp** cards for `bench-startup` and
  `string-concat` now say this. Whether to link non-PIE (giving up ASLR for the binary's own
  code) is the maintainer's decision, tracked in #11158.
- **word-count** has drawn level with rakupp. The split and for-loop allocation work removed most
  of its gap.
- **The jemalloc preload no longer helps across the board (#19198).** It now costs startup-bound
  rows 7-11%, and its gain on the allocation-heavy rows has roughly halved: word-count -10% →
  -6%, split-subst -15% → -8%. ctor's -14% (previously -5%) is within this box's noise. These are
  still preloads. #19198's real test is a `#[global_allocator]` build, which has not been made.
- **What remains on the heavier rows does not move with these changes.** ctor (1.5x),
  yaml-parse-big, regex-capture and ripemd-rounds (~1.4x) have flat instruction counts, so they
  sit with instruction speed (#19199, #15737) and per-opcode cost (#8819).

## Re-measurement (2026-11-29, JIT-on)

Bench CI (Xeon 6975P, `main` `3f04da3f`, 2026-11-29 21:42Z), JIT-on rows:

| row | mutsu | rakupp | ratio |
|---|---:|---:|---:|
| string-concat@section+jit | 0.0073 s | 0.0007 s | 10.4x |
| string-concat+jit | | | 3.86x |
| bench-string@section+jit | | | 1.65x |
| bench-string+jit | | | 1.72x |

### string-concat: fixed per-layer cost, not copying (#19681)

The startup explanation above covers the whole-process row; the `@section` row is the loop
itself. Callgrind (profiling build, `main` `3f3eae13`) on `for ^N { $s ~= 'x' }` in a sub, at
150k and 300k iterations: **~1,090 instructions per iteration**. The in-place append of
#8695/#8725 is in effect, so none of it is copying (`memcpy` is the amortized realloc, ~17 Ir):

| per iteration | Ir |
|---|---:|
| `for` driver (`exec_for_loop_int_range`, writeback, stack truncate) | ~207 |
| JIT body re-entry (`run_range_polled`, `try_enter_range`) | ~140 |
| `CheckReadOnlyModify` / `LoadConst` shims | ~137 |
| `ConcatAssignLocal` gates (scalar-store metadata lanes 169, env probe, `user_infix_override`, view tests) | ~493 |
| the append itself | ~94 |

A rope or strand representation would remove none of these rows. ADR-19288's loop kernels skip
all of them, but carried only `Int`/`Num` slots. The accepted
[ADR-19681](adr/19681-loop-kernels-carry-append-only-str-slots.md) lets a kernel carry a `Str`
slot the body only appends non-composing literals to: the string stays in its slot, the kernel's
word is its byte length, and a bail truncates the bailed iteration's appends off.

On the branch, the same loop is **~253 Ir per iteration** (45.4M / 83.3M Ir at 150k / 300k).
Local `@section` medians of 7 (4-core container, the same profiling binary with
`MUTSU_KERNEL=off` as the baseline, rakupp v5.9.0 in a sandbox):

| row | kernel off | kernel on | rakupp |
|---|---:|---:|---:|
| string-concat@section | 8.75 ms | 3.02 ms | 0.78 ms |
| bench-string@section | 11.72 ms | 11.31 ms | 6.36 ms |

What is left on `string-concat` is the helper call (two `Str` views and a 1-byte `memcpy` per
append) and the buffer growth. `bench-string`'s concatenation loop is only 10k iterations of its
workload; its split/join and regex loops (not kernel shapes) dominate the remaining gap.

A follow-up moved a literal of up to 7 bytes into the helper call's immediate. The helper now
pushes it with one payload probe of a unique flat buffer, and `append_nfc` pushes a single byte
without `memcpy`. The loop is down to **~138 Ir per iteration**, and the local
`string-concat@section` median went from 3.47 ms to 2.18 ms on the same profiling build, against
rakupp's 0.78 ms. The remainder is roughly 31 Ir of kernel loop (counter, snapshot, call setup),
~55 Ir of helper (payload probe, `Arc::get_mut`, length check) and ~30 Ir of push.

A second follow-up made the helper's steady state a leaf. It inlines the unique-flat-buffer push
into the helper entry, moves every other shape to a cold path, and has the `Str` probe test the
word's tag with one masked compare instead of `classify`. That brings the loop to **~95 Ir per
iteration**. The fastest local release-build `string-concat@section` run went from ~1.85 ms to
~1.51 ms (rakupp ~1.0 ms on the same container). What is left is ~31 Ir of kernel loop and
~64 Ir of helper. The largest single item in the helper is `Arc::get_mut`'s weak-count
compare-exchange: few instructions, but a locked operation.

ADR-19681 D6 removed that compare-exchange from the steady state. A run moves the slot's buffer
out on its first append, holds it in the loop context and puts it back at every exit and poll.
The loop is down to **~71 Ir per iteration**, and the fastest local
`string-concat@section` run is ~0.52 ms, against rakupp's ~0.97 ms on the same container.

## Regex rows vs Raku++ v5.9.0, JIT on (2026-11-29, `main` `3f3eae13`)

The six regex rows on CI's `@section+jit` series (Xeon 6975P, 2026-11-29 21:42Z), with
local warm sections for comparison. The local figures are the minimum of 5 runs on the 4-core
container, profiling build, JIT on:

| row | CI mutsu/rakupp | local mutsu | local rakupp | local ratio |
|---|---:|---:|---:|---:|
| bench-regex-assertion | 1.98 | 11.7 ms | 5.9 ms | 1.97 |
| bench-regex-split-subst | 1.87 | 21.9 ms | 10.4 ms | 2.11 |
| bench-regex-long-subject | 1.67 | 2.5 ms | 1.5 ms | 1.63 |
| bench-regex-global | 1.51 | 19.9 ms | 12.4 ms | 1.61 |
| bench-regex-capture | 1.39 | 30.0 ms | 21.2 ms | 1.41 |
| bench-regex-match | 1.23 | 16.9 ms | 13.0 ms | 1.31 |

The JIT does not compile the matcher, so JIT on and off agree on these rows (#19199).

### Instructions against cache and branch misses

`BENCH_DET=1` (startup plus one workload), `cachegrind --cache-sim=yes --branch-sim=yes`. An
empty program is 2.6M instructions on mutsu and 9.2M on rakupp, so startup is not what separates
them:

| row | Ir mutsu / rakupp | I1 misses | D1 misses | cond. mispredicts | ind. mispredicts |
|---|---:|---:|---:|---:|---:|
| assertion | 144.2M / 105.5M | 4.75M / 0.48M | 0.65M / 0.26M | 0.86M / 0.55M | 0.57M / 0.16M |
| split-subst | 218.0M / 156.7M | 0.12M / 0.04M | 1.18M / 0.95M | 0.59M / 0.33M | 0.02M / 0.07M |
| long-subject | 55.9M / 51.3M | 0.18M / 0.03M | 0.33M / 0.25M | 0.31M / 0.21M | 0.04M / 0.03M |
| global | 199.2M / 170.5M | 2.65M / 0.49M | 1.09M / 1.21M | 1.13M / 0.78M | 0.24M / 0.17M |
| capture | 312.8M / 279.0M | 9.83M / 7.01M | 1.65M / 1.97M | 2.50M / 2.02M | 1.32M / 0.55M |
| match | 199.0M / 216.1M | 7.65M / 1.27M | 1.05M / 0.40M | 1.22M / 1.14M | 0.86M / 0.50M |

The rows fall into two groups:

- **Short subjects, many matches** (match, capture, assertion, global). The I1 misses run at
  1.4-10x rakupp's while the instruction counts sit within ±40%. On match mutsu runs *fewer*
  instructions and still loses. Per match there are ~800 I1 misses, so ~50 KB of distinct code
  is touched for each `$l ~~ /…/`. callgrind splits a match (~14k Ir) into ~6.6k inside
  `regex_match_with_captures_value` and **~7.3k in the smartmatch wrapper around it**: topic and
  readonly save/restore, closure-scope install, `$/` binding, `Match` construction, three dispatch
  layers. No single function dominates. The breadth is the cost, which matches #15737's
  description of wide Raku-level code. Filed as #19683.
- **Long subjects, few calls** (split-subst, long-subject). Neither I-cache nor branches separate
  them from rakupp much. On split-subst the gap is instructions (+39%), and ~25% of them are
  glibc malloc/free for only ~130k allocations. They come from two allocations per split piece,
  a doubling piece `Vec` that reaches 4.7 MB, and the subject's `Arc<[char]>`. Filed as #19685.
  long-subject is 2.5 ms against 1.5 ms. Its fixed per-call setup is visible at that size, and
  the row is small in absolute terms.

Row-specific costs found along the way:

- **assertion**: look-behind. Each `<?after X>` / `<!after X>` evaluation re-derived `X`'s
  grapheme bound (~230 Ir) and reversed its window through two heap allocations and a
  per-character cluster walk (~1.4k Ir). That was ~2.9k Ir per evaluation and ~14% of the row.
  Fixed in this survey's PR: the bound of a rule-free pattern is memoized on the pattern, and a
  window of at most 64 one-codepoint clusters is reversed on the stack. The row went from 143.4M
  to 132.1M instructions (-7.9%), and the warm section fell 6-7% (median of 15 interleaved runs).
- **match**: `/ $needle \d+ /` re-runs `parse_regex` twice per match (~4.5k + ~2.2k Ir), although
  `$needle` never changes. The match-time-scalar rewrite runs before any parse cache is consulted.
  Filed as #19684.

### Code layout moves these rows by a few percent

The look-behind change does not touch `bench-regex-match`'s path: its instruction count is
unchanged (199.02M against 199.08M). Even so, its warm section measured +3.5% in two interleaved
15-run A/Bs, and cachegrind shows +2.5% I1 misses (7.65M → 7.85M). The binary's layout moved.
At ~800 misses per match these rows sit on the edge of L1i, so any change elsewhere in the binary
can shift them by a few percent. Read a single-digit move on match, capture or global
accordingly, and prefer instruction and I1-miss counts from cachegrind over one wall-clock A/B.
Shrinking the per-match code footprint (#19683) is the durable fix, because it takes these rows
off that edge.

## bench-string vs Raku++ v5.9.0 (2026-12-01, `main` `03c26484`)

CI's `bench-string@section+jit` was 1.43x Raku++ (Xeon 6975P). The workload has three loops,
measured separately as warm sections (local, 4-core container, profiling build, JIT on, rakupp
v5.9.0 in a `bwrap --unshare-net` sandbox):

| loop | mutsu | rakupp |
|---|---:|---:|
| `$s = $s ~ "x"` × 10k | 0.18 ms | 0.10 ms |
| `my @parts = $str.split(" "); @parts.join("-")` × 1k | 6.17 ms | 4.53 ms |
| `"hello world 42 foo" ~~ /\d+/` × 5k | 6.55 ms | 4.80 ms |

The concatenation loop is the ADR-19681 kernel and no longer matters here. Instructions per
iteration (callgrind, the difference between an N and a 2N run, so startup and one-time JIT
compilation cancel):

| loop | mutsu | rakupp |
|---|---:|---:|
| split/join | 39.7k | 32.0k |
| regex match | 8.27k | 8.2k |

**split/join** (#19748). Splitting is ~6.1k of the 39.7k (#19685 covers its allocations). The
rest was two costs outside it:

- `List.join` spent ~11.2k on nine words. It walked the receiver for a zero-denominator
  Rational, again for a `Proxy`, then probed each element with `str_needs_dispatch` (a recursive
  walk with a `HashSet`, ~337 Ir per element), and copied each element into a `String` before
  the join copied it again. None of these can find anything in a list of plain `Str`, so such a
  list is now joined in place with `str_prim::join_str_values` (ADR-0117's shared primitive).
  That is ~2.2k.
- `my @parts = <list>` copied the new array element by element (~1.5k). `exec_set_local_op_inner`
  stored the value with a clone that it kept alive to the end of the store, so
  `copy_for_list_assignment` always saw the container as shared. The value is now moved into the
  slot. A list another holder can reach (`my @b = @a`) is still copied, and a list assignment
  still settles holes and an undeclared `is default` in place.

That brings split/join to **~29.2k Ir per iteration**, below rakupp's 32.0k. Interleaved warm
sections (median of 15, same container):

| row | before | after | rakupp |
|---|---:|---:|---:|
| bench-string@section | 12.97 ms | 11.73 ms | 9.66 ms |
| split/join loop | 6.17 ms | 4.58 ms | 4.53 ms |
| regex loop | 6.55 ms | 6.51 ms | 4.80 ms |

**regex** is what remains. mutsu runs the same number of instructions as rakupp per match, and
still takes ~35% longer. This is the short-subject regex group of the section above: the cost is
the I-cache footprint of one match, not its instruction count. Of the 8.27k, ~2.8k is the engine
(`regex_match_with_captures_value`), and ~2.9k is the smartmatch wrapper: `$/` binding
(`assign_routine_owned`, ~650), `Match` construction (~460), and `MatchTarget::new`, which
rebuilds the subject's `Arc<[char]>` on every match (~420).

## Reproducing

```bash
# rakupp, the release this survey measured (bench.yml now pins v5.9.0)
curl -fsSL -o r.tgz https://github.com/ash/rakupp/releases/download/v5.0.1/rakupp-linux-x86_64.tar.gz
tar xzf r.tgz   # -> rakupp/bin/rakupp

# instructions (both are single-process, so the totals compare directly)
MUTSU_JIT=off valgrind --tool=callgrind target/profiling/mutsu benchmarks/<b>.raku
valgrind --tool=callgrind rakupp/bin/rakupp benchmarks/<b>.raku

# cache / branch simulation
valgrind --tool=cachegrind --cache-sim=yes --branch-sim=yes <binary> benchmarks/<b>.raku

# allocator A/B
LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libjemalloc.so.2 target/release/mutsu benchmarks/<b>.raku

# startup page faults: run each binary under os.wait4() and read ru_minflt / ru_stime;
# resident text: run `sleep 1` and read /proc/<pid>/smaps
```
