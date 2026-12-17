# ADR-22566: The evaluator is split again: `mutsu-prims` below the runtime, `mutsu-vm` above it

- **Status**: Accepted (maintainer, via project chat, 2026-12-18 07:47 JST; proposed 2026-12-18)
- **Date**: 2026-12-18
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22566](https://github.com/tokuhirom/mutsu/issues/22566)
- **Related**: [ADR-22524](22524-evaluator-split-from-core-and-compiler-crates.md) (the split
  below the evaluator and the crates.io publication; this ADR reuses its methods),
  [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) /
  [#10779](https://github.com/tokuhirom/mutsu/issues/10779) (subsystem holders),
  [ADR-0117](0117-str-methods-and-nqp-ops-share-one-routine.md) /
  [ADR-0118](0118-int-operators-share-one-routine.md) (one home per primitive)

## 1. Context

ADR-22524 moved the value model, the bytecode, `Env`, the GC (`mutsu-core`) and the compiler
(`mutsu-compiler`) out of the root package. The maintainer asked (2026-12-18 JST) to split the
Interpreter itself next. What is left in `mutsu` is the evaluator: all counts below are from
`main` at 2026-12-18, `.rs` files including their unit tests.

| part | files | lines |
|---|---|---|
| `src/runtime` | 1,273 | 431k |
| `src/vm` | 576 | 224k |
| `src/builtins` | 406 | 96k |
| `src/trir` (run-time half) | 22 | 6k |
| the rest (`analysis`, `crash_report`, `precomp`, `embed`, glue) | ~40 | ~5k |

**Three reasons to split.**

- **crates.io.** `mutsu` packages to **8.59 MiB** against crates.io's 10 MiB limit
  (`make check-package-size` fails at 9 MiB). Its two largest inputs are compiled-in Rakudo
  snapshots under `src/builtins` (`rakudo_method_tables.txt`, `rakudo_candidates.txt`, 1.5 MB
  each). One more quarter of growth blocks a release.
- **Rebuild time.** A debug rebuild of the `mutsu` crate takes ~142 s on the 4-core container
  (`-Z time-passes`): type checking 39 s, borrow checking 27 s, coherence 17 s and metadata
  20 s run on one thread, codegen and LLVM (~45 s) in parallel. Every evaluator edit pays the
  whole serial front end, whichever part it touches.
- **Layering.** Nothing stops `vm` and `runtime` calling each other, and they do.

**How the three parts are coupled.** Almost every evaluator function is a method on
`Interpreter` (`impl Interpreter` blocks in 920 runtime files and 545 VM files), and a crate can
only add inherent methods to its own types. A scan of method names defined in each directory's
`impl Interpreter` blocks and of `.name(` call sites elsewhere (names defined in one directory
only) gives:

| caller → definer | calls | distinct methods |
|---|---|---|
| `vm` → `runtime` | 5,408 | 1,039 |
| `builtins` → `runtime` | 992 | 549 |
| `runtime` → `vm` | 793 | 286 |
| `trir` → `runtime` | 80 | 39 |
| `builtins` → `vm` | 57 | 45 |

Methods defined: 6,007 in `runtime`, 3,210 in `vm`, 103 in `trir`, **none in `builtins`**.
`builtins` holds free functions. 165 of its 406 files (33k lines) do not name `Interpreter`,
`crate::runtime`, `crate::vm` or `crate::trir` at all: the string and arithmetic primitives
(`str_prim`, `arith`), the Unicode tables (`uniprop`, `unicode_*`, `cclass`, `nfc`), 104 of
`method_table`'s files (static rows and predicates), the stream decoder, SHA-1. `runtime` and
`vm` reach `builtins` by path 1,039 times; `method_table` alone is 236 of them.

The `runtime` → `vm` direction is small and mostly misplaced code: the most called VM-defined
methods from `runtime` are `vm_call_on_value` (28), `try_compiled_method_or_interpret` (24),
`eval_decl_trait_arg` (23), `current_source_file` (21), the lazy-list reifiers
(`reify_map_grep_seq`, `force_lazy_list_vm`, `reify_seq_body`, ~50 together),
`get_env_with_main_alias` and `with_catch_marker`. Several are not about running bytecode at all.

## 2. Decision

### D1. Three evaluator crates, layered, with `mutsu` on top

```
mutsu-syntax ← mutsu-core ← mutsu-compiler
                    ↑
               mutsu-prims      (new: pure primitives and tables)
                    ↑
              mutsu-runtime     (today's root minus the VM: Interpreter, runtime, the
                    ↑            builtins that need an interpreter)
                mutsu-vm        (new: the bytecode VM's op handlers, TRIR's run-time half)
                    ↑
                  mutsu         (the root package: `mutsu::embed`, the start-up that installs
                    ↑            the VM's hooks, re-exports for the binaries)
        mutsu-cli / mutsu-wasm / mutsu-lsp
```

`mutsu-prims` sits below the runtime; `mutsu-vm` sits **above** it, because the VM calls the
runtime seven times more often than the reverse. The published name `mutsu` stays the crate an
embedder depends on, and `mutsu::embed`'s paths do not change.

### D2. `mutsu-prims`: the builtins that do not need an interpreter

The `builtins` files that name neither `Interpreter` nor the runtime, VM or TRIR move into
`crates/mutsu-prims`, with the data they compile in (the Rakudo snapshots, the UCD tables).
Membership is decided by the code, not by directory: a file that calls into the runtime stays,
and an impure helper inside a mostly pure module is split out first (ADR-22524 D3's rule: move
pure code down as code, never behind a hook). `mutsu` re-exports the moved modules under their
old paths (`pub(crate) use mutsu_prims::str_prim;`), as ADR-22524 did, so call sites do not
change. ADR-0117/0118's single home for each primitive is unchanged; the home just lives one
crate lower.

### D3. The runtime stops naming the VM

Before `mutsu-vm` can exist, the `runtime` → `vm` edges go to zero, ratcheted like
`check-layer-deps` was for the compiler (a per-file count that only goes down):

1. A method defined in `src/vm` that runs no bytecode (`current_source_file`,
   `get_env_with_main_alias`, the reifiers, `with_catch_marker`, ...) moves into `src/runtime`
   or onto its subsystem holder (ADR-10779), unchanged.
2. What is left is the runtime asking the VM to run code: calling a closure or compiled
   routine, dispatching a compiled method, running a nested unit. These go through one hook
   table, `VmHooks`, defined in `mutsu-runtime` and installed at start-up by `mutsu` (D5) (the
   `compile_hooks` pattern of ADR-22524). Each hook is one indirect call on paths that already
   cost a frame set-up, so no hot op-to-op path goes through one.
3. Paths into VM types (`crate::vm::vm_stats`, `VmCallFrame`, `HandlerInstallScope`; ~220
   references) move with the types they name into the runtime or `mutsu-core`.

### D4. `mutsu-vm`: the op handlers as extension traits on `Interpreter`

`src/vm` moves into `crates/mutsu-vm`. Its `impl Interpreter` blocks cannot stay inherent in
another crate, so each file's block becomes `pub(crate) trait Vm<FileStem> { ... }` plus
`impl Vm<FileStem> for Interpreter`, generated by a script from the existing signatures, and
`mutsu-vm`'s prelude imports every such trait so `self.method()` keeps resolving (the
`{Type}{FileStem}Ext` technique ADR-22524 used for 26 impl blocks, here applied to 545). The
runtime methods the VM calls (5,408 sites, ~1,040 methods) become `pub` on `Interpreter` in
`mutsu-runtime`, which, like `mutsu-core`, is an implementation crate with no API guarantee.

### D5. `mutsu` becomes the thin top crate

After slice 3 the root package holds only what has to see both the runtime and the VM:
`mutsu::embed` (ADR-22524 D9), the start-up that installs `VmHooks` before an interpreter runs
(`Interpreter::for_entry`'s callers), and `#[doc(hidden)]` re-exports of `mutsu_runtime` and
`mutsu_vm` for `mutsu-cli`, `mutsu-wasm` and `mutsu-lsp`, so their `mutsu::...` paths keep
working. The runtime moves to `crates/mutsu-runtime` in the same slice, a rename of today's
`src/` minus `src/vm` and `src/trir`.

### D6. Run time must not change

As ADR-22524 D4: the `mutsu-vm` move merges only with a callgrind A/B (`scripts/bench-det.sh`,
the #14633 rows, both binaries from the same `main`). The VM → runtime boundary carries 5,408
call sites on the hottest paths, far more than the core boundary did (+3.6% before `#[inline]`
work there), so the remedy order is: `#[inline]` on the runtime methods the profile shows as new
out-of-line calls; then `lto = "thin"` (or `codegen-units = 1`) for the release and profiling
profiles, with the build-time cost stated; and if neither brings the A/B back to noise, the VM
stays in the runtime's crate, D4 and D5 are withdrawn, and D2 and D3 stand on their own.

### D7. Slices

1. **`mutsu-prims`** (D2): the pure builtins and the snapshots move; ratchet scripts and CI
   learn the crate; `check-package-size` and `publish-crates.sh` cover it. Independent of the
   rest.
2. **`runtime` → `vm` edges to zero** (D3), in two or three PRs (moves, then the hook table),
   with the ratchet.
3. **`mutsu-runtime` and `mutsu-vm`** (D4, D5): the trait generator, the two moves, the A/B
   (D6). One PR; the new crates join `publish-crates.sh`, the pins and the size guard in it.

Few, large PRs, other threads told before a move (ADR-22524 D5).

## 3. Consequences

- **crates.io.** Measured by compressing the files (`tar czf`): the primitives and snapshots of
  slice 1 are ~0.55 MiB, the VM and TRIR ~2.7 MiB, the runtime ~4.9 MiB. Slice 1 alone buys
  ~0.5 MiB of headroom; after slice 3 the largest archive (`mutsu-runtime`) is ~5 MiB, half the
  limit.
- **Rebuild time.** An edit under the VM recompiles only `mutsu-vm` (about a third of the
  evaluator's front end); an edit in the runtime still rebuilds both. An edit in a primitive
  rebuilds everything above it, as now.
- **Boundaries** become compiler-enforced: the runtime cannot name the VM, and primitives cannot
  reach an interpreter.
- **Cost.** Slice 3 rewrites the header of 545 VM files (generated, reviewable as a script plus a
  mechanical diff) and widens ~1,000 runtime methods to `pub`. Trait methods need their trait in
  scope; the prelude import keeps that to one line per file.
- **Risk.** D6 may show a run-time cost the inline work cannot remove; then slice 3 is not merged
  and the first two slices still pay for themselves (size, layering).

## 4. Alternatives considered

- **Finish ADR-10779's decomposition first (move the ~700 multi-holder methods onto holder
  types) and split by subsystem.** It would give smaller, semantic crates, but the holders'
  field types are runtime types, so a holder cannot move below the runtime without most of the
  runtime; it does not shrink `mutsu`'s archive or its front end for months. Kept as
  independent work (#10779), not a prerequisite.
- **Put the VM below the runtime.** The VM calls the runtime 5,408 times and the runtime calls
  the VM 793 times; inverting would hook the larger direction. Rejected.
- **Ask crates.io for a larger limit instead.** Possible, and still the fallback if slice 3 does
  not merge (ADR-22524 D8), but it fixes neither the rebuild time nor the layering.
- **Split `runtime` by directory (types, dispatch, modules, ...).** Its subdirectories call each
  other through `Interpreter` methods as freely as `vm` and `runtime` do; each cut would need
  the trait treatment of D4 with no single direction to hook. Not now.

## 5. Open points

- Whether the TRIR run-time half (`src/trir`, 6k lines) goes with the VM; slice 3 counts its
  edges and picks.
