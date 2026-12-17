# ADR-22524: The evaluator is split from the layers below it (`mutsu-core`, `mutsu-compiler`) and published as the `mutsu` library

- **Status**: Accepted (maintainer, via project chat, 2026-12-17 19:38 JST; proposed 2026-12-17)
- **Date**: 2026-12-17
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22524](https://github.com/tokuhirom/mutsu/issues/22524)
- **Related**: [ADR-21905](21905-parser-in-its-own-crate-for-external-tools.md) (the parser split,
  finished in #22523; this ADR reuses its method),
  [ADR-20842](20842-crate-layout-library-and-thin-outer-crates.md) (crate layout),
  [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) /
  [#10779](https://github.com/tokuhirom/mutsu/issues/10779) (subsystem holders and the
  `check-layer-deps` ratchet), [ADR-21711](21711-remaining-handoff-fields-end-state.md)
- **Supersedes in part**: ADR-20842 D1's "the Rust API is not stable" for the embedding API of
  D9, and answers ADR-20842 D5 (publication) and ADR-21905 §5 (a version for `mutsu-syntax`)

## 1. Context

The maintainer's priority (2026-12-17): crate separation is the main goal for now, the parser
first and the evaluator next. Once the evaluator is separated, the maintainer wants to publish
it as a library (2026-12-17). The parser left the library in #22523 (`crates/mutsu-syntax`).
What is left in the root package `mutsu` is still one crate. All counts below are from `main` at
1c799774 (2026-12-17), non-test code, `crate::<module>` paths per file.

**Size.** `src/` holds ~965k lines in 78 top-level modules:

| part | modules | lines |
|---|---|---|
| `runtime` | 1 | 429k |
| `vm` | 1 | 222k |
| `builtins` | 1 | 95k |
| `compiler` | 1 | 64k |
| `trir` (tracing IR: compile and run) | 1 | 12k |
| value model, GC, environments, bytecode and leaf tables (see D1) | 42 | 131k |
| the rest (`precomp`, `repl*`, `analysis`, `doc_mode`, small glue) | 31 | ~12k |

**The lower layers are already clean.** `scripts/check-layer-deps.py` (#10779) forbids the lower
layers (`value`, `gc`, `env`, `opcode`, `regex_syntax`, `trir_ir`, the leaf tables) from naming
`runtime`, `vm`, `compiler`, `builtins` or `trir`, and its baseline is now **0**. Following every
`crate::` path from those modules, without passing through the five upper ones, reaches 42
modules (131k lines). From that set only these edges still lead upward:

- `profile` → `runtime` / `vm`: 8 (report rendering and sampler hooks)
- `precomp_codec` → `trir`: 3 (encoding TRIR call sites)
- `light_closure_shape` → `runtime`: 2; `compiled_lazy` → `runtime`: 1;
  `opcode/fixed_container_locals` → `runtime`: 1
- `value/host_value_ext` → `syntax_host`: 1

plus 26 inherent `impl` blocks that the upper modules write for types defined below them
(`impl CompiledCode` ×4 in `vm`, `MapGrepPlanSlot`, `KeeperMark`, `RegexCaptures`, the
`NqpAttr*` sites, `TrChunk`/`TrLink`/`TrForward`, ...). Rust only allows an inherent impl in the
crate that defines the type, so each one has to move down or become an extension trait.

**The compiler is nearly a leaf.** `compiler` names the evaluator ~184 times (`runtime` 139,
`builtins` 14, `trir` 12, `lexical_builtin_op` 13, `vm` 3, small ones). Almost all are static
helpers and catalogs: `runtime::term_names` (57), `runtime::native_types` (16),
`runtime::utils` (14), `runtime::lexical_imports` (12), associated functions such as
`Interpreter::is_builtin_function` / `is_pseudo_package_name` / `concat_values`, the numeric
primitives `builtins::arith_*` used by constant folding, and `builtins::method_table`'s static
predicates (`vivifies_undefined_receiver`, ...). The compiler holds no `&mut Interpreter`
outside tests: it never runs user code (BEGIN runs in the evaluator, between compile steps). The
one real call is into the TRIR compiler (`trir::compile::compile_routine`).

**The evaluator is one piece.** `runtime` and `vm` both implement `Interpreter` (976 and 543
`impl Interpreter` blocks; `trir` has 16) and call each other 1,541 / 209 times. `builtins` has
no `impl Interpreter`, but names `runtime` 715 times (199 of them `Interpreter`, ~400 distinct
methods) and is named by it 650 times. Because of the inherent-impl rule, `runtime` and `vm`
cannot be in different crates unless `Interpreter`'s methods become trait methods.

**Build time today** (4-core container, `-j 3`, `cargo build -p mutsu-cli`):

| build | time |
|---|---|
| debug, from scratch: whole build / `mutsu` crate / `mutsu-syntax` | 241 s / 180 s / 53 s |
| debug, after a one-line edit in `src/value/mod.rs` | 31 s |
| debug, after a one-line edit in `src/runtime/mod.rs` | 29 s |
| release, from scratch: whole build / `mutsu` crate / `mutsu-syntax` | 568 s / 468 s / 152 s |

Incremental compilation already makes the debug edit loop independent of where the edit is, so
a split does not make that loop faster. Release and profiling builds are not incremental: every
edit recompiles the whole `mutsu` crate, which is the build every perf A/B waits on.

**Publication needs the split.** crates.io rejects a `.crate` archive over 10 MiB
(10,485,760 bytes; ADR-20842 D5 named this limit). A gzip tarball of today's `src/` is
11.55 MB, so the library cannot be published as one crate. Split as D1 proposes, the parts are
(gzip of their source files, which approximates a `.crate` archive; 2026-12-17): `mutsu-syntax` 3.20 MB, `mutsu-core` 1.54 MB,
`mutsu-compiler` 0.77 MB, the evaluator 9.23 MB. The evaluator fits, with ~1.2 MB of headroom.

**What an embedder has today.** `mutsu-wasm` embeds the library with
`Interpreter::for_entry(Entry::Library)` and `Interpreter::run(&str) -> Result<String,
RuntimeError>`, and `ReplSession`. Next to those, the crate root exports what the CLI needs
(`crash_report`, `native_exit_gate`, `profile_configure`, `dump_ast`, `arm_stack_guard`,
`gc_register_main_thread`, ...) and the internal `Value`. `use Test` and the other modules of
`modules/Rakudo-Core` (248 KB: `Test`, `NativeCall`, `Pod`, `CompUnit`, `Telemetry`, RakuAST
helpers) are found on disk next to the executable or through the `MUTSU_BUNDLE_DIR` environment
variable (`mutsu-syntax`'s `bundle_paths`), which a library cannot rely on.

## 2. Decision

### D1. Three crates: `mutsu-core` ← `mutsu-compiler` ← `mutsu` (the evaluator)

- **`crates/mutsu-core`**: the 42 modules of §1's lower set: `value`, `gc`, `env` and its
  `env_*` helpers, `opcode` and the bytecode side tables (`opcode_sites`, `binding_desc`,
  `param_bind_shape`, `param_code`, `routine_scans`, `const_pool_stats`, `static_code_info`,
  `lex_scope`, `compiled_lazy`, `compiled_operator`), `trir_ir`, `regex_syntax`,
  `regex_diagnostics`, `precomp_codec`, `profile`, `alloc_stats`, `rakuast_model`,
  `scheduler_host`, `supply_serialize`, `thread_compat`, `wasm_sched`, `stats_gate`,
  `spec_gate`, `static_str`, `native_values` and the other leaf modules in that set. It depends
  on `mutsu-syntax`.
- **`crates/mutsu-compiler`**: `compiler`, `lexical_builtin_op`, `outer_frame_vars`,
  `coverage_log` and the helpers D3 moves. It depends on `mutsu-core`.
- **`mutsu`** (the root package) keeps the evaluator: `runtime`, `vm`, `builtins`, `trir`, and
  the glue above them (`precomp`, `repl*`, `analysis`, `doc_mode`, `syntax_host`,
  `crash_report`, ...). The outer crates (`mutsu-cli`, `mutsu-wasm`, `mutsu-lsp`) keep depending
  on `mutsu` only.

The membership is the ratchet's file list (D6), not this prose; a module that turns out to
belong on the other side moves by changing that list.

**Paths do not change for code above.** `mutsu-core`'s `lib.rs` re-exports the `mutsu-syntax`
modules its files name (`pub use mutsu_syntax::ast;` ...), so `crate::ast::Expr` inside a moved
file keeps working. `mutsu-compiler` re-exports `mutsu-core`'s modules the same way, and
`mutsu`'s `lib.rs` re-exports both (`pub(crate) use mutsu_core::value;` ...), as it does for
`mutsu-syntax` today. `crate::value::Value` in the evaluator, and in other threads' open PRs,
compiles unchanged.

**Visibility.** Items that a lower crate marks `pub(crate)` and an upper crate uses become `pub`
(4,813 `pub(crate)` in the core set today; the move rewrites them mechanically, as #22523 did).
The new crates are internal: their `lib.rs` says the API is mutsu's own and unstable, and
nothing but `mutsu` is supported to depend on them. They are published only because a published
`mutsu` cannot depend on unpublished crates (D8).

**Features.** `mutsu-core` and `mutsu-compiler` get the features their files test
(`native`, `jit`, `wasm`, `alloc-stats`; 37 `cfg(feature = ...)` sites in the core set), and
`mutsu`'s features forward to them, as `native` already forwards to `mutsu-syntax/native`.

### D2. `mutsu-core` reaches the evaluator only through hook tables

The few upward calls left in §1 go the way `scheduler_host` and ADR-21905's hooks already do:
`mutsu-core` defines a small table of function pointers, `mutsu` installs it at start-up, and the
call site calls through it. A call that needs nothing from the evaluator moves down instead:

- `profile`'s report and sampler code that reads `Interpreter`/VM state moves up into the
  evaluator; the counters and the profile data stay in core.
- The TRIR call-site types the codec encodes move into `trir_ir` (core), where the rest of the
  TRIR data already is.
- The 26 inherent impls: an impl that uses only core moves next to its type; one that needs the
  evaluator becomes an extension trait in `mutsu` with the same method names, so its callers do
  not change (ADR-21905 D3 did this for `FunctionDef::compiled_fn`).
- `#[cfg(test)]` modules inside core files that build an `Interpreter` move to the `mutsu` side
  as `#[cfg(test)] #[path = ...] mod x;` (the form #22523 used, which `check-panic-surface`
  already skips).

None of these is on a per-op path today except possibly the `profile` sampler hook, which runs
only with profiling on.

### D3. `mutsu-compiler` runs no code, and its helpers move down

The compiler stays free of `Interpreter`: §1's static helpers and catalogs move into
`mutsu-core` (`term_names`, `native_types`, the parts of `runtime::utils` and
`runtime::lexical_imports` the compiler reads, the associated functions that are catalog lookups,
`arith_*` and the other numeric primitives constant folding uses, `method_table`'s static
predicates). They move as code, not behind hooks, so the compiler's results cannot depend on
evaluator state.

The TRIR compiler (`trir::compile`) is the one real call. It moves into `mutsu-compiler` with the
compiler if, after the helpers above have moved, it names nothing in the evaluator but static
helpers (its run-time half stays in `mutsu`). If it does need evaluator state, the compiler
calls it through one hook installed by `mutsu`. The slice counts its edges and picks; either way
the compiler crate stays free of `Interpreter`.

### D4. Run time must not change: the move PRs carry a callgrind A/B

Inside one crate, rustc can inline any function into any caller. Across crates it inlines only
generic functions, `#[inline]` functions and very small leaf functions. `Value`, `Env` and GC
methods are on every hot path of the VM, so the core move can slow the interpreter down even
though no code changes.

The core move PR (and the compiler move PR, for module load and `use Test`) merges only with a
callgrind A/B following the `perf-tuning` skill (cold/warm precompilation, both binaries built
from the same `main`): `scripts/bench-det.sh` on the benchmark suite and the method-call /
loop-kernel rows #14633 tracks. The bar is the project's usual "no regression beyond noise". The
remedy, in this order:

1. `#[inline]` on the core functions the profile shows as new out-of-line calls;
2. if that is not enough, `lto = "thin"` in the `release` and `profiling` profiles, with the
   build-time cost measured and stated in the PR.

### D5. Few, large PRs, with other threads told before a move

Per the maintainer (CI cost), the work is a handful of PRs, each through the full local gate:

1. **Core edges.** D6's ratchet for both new crates with today's counts, D2's cuts and the 26
   inherent impls. Behaviour does not change; the core baseline reaches 0.
2. **Core move.** Create `crates/mutsu-core`, `git mv` the files, re-exports, `pub(crate)` →
   `pub`, features, CI `-p` lists and `default-members`, and the scripts that scan `src/` also
   scan the new crate (as #22523 did for `crates/mutsu-syntax/src`). D4's A/B.
3. **Compiler.** D3's helper moves, the TRIR decision, then `crates/mutsu-compiler`. One or two
   PRs depending on size. D4's A/B on module load.
4. **Embedding API.** D9's `mutsu::embed`, the built-in core-module repository, `#[doc(hidden)]`
   on the rest, and an example plus integration tests that use only `mutsu::embed` from outside
   the workspace's crates. `mutsu-wasm` moves onto it where it fits.
5. **Publication.** D8's `include` lists, exact version pins, the package-size guard, and the
   `cut-release` change (maintainer review, CODEOWNERS). Nothing is uploaded until a release is
   asked for.

Slices 4 and 5 do not depend on 2 and 3 for their design, but they ship after 3, because only
then do the archives fit.

AGENTS.md's layering rule ("The lower layers do not name the upper ones") and its architecture
line are updated in the move PRs; those edits need the maintainer's review (CODEOWNERS).

A move PR contains only the move and mechanical edits (paths, visibility), so a concurrent PR that
edits a moved file still merges through git's rename detection. Before opening a move PR, the
thread tells the threads working on the same files (the #14633 work on `opcode.rs`, `value/`,
`env/`; the method-table and loop-kernel files stay in the evaluator and are not moved) and
merges `origin/main` right before it lands.

### D6. A ratchet holds each boundary before its files move

`scripts/check-layer-deps.py` gets the file lists of `mutsu-core` and `mutsu-compiler`. A core
file may not name a module outside the core list; a compiler file may not name the evaluator.
Per-file counts start at today's values in a baseline and may only fall. A move happens when its
baseline is empty; after the move the compiler enforces the boundary and that part of the ratchet
is removed, as it was for `mutsu-syntax`.

### D7. The evaluator stays one crate

`runtime`, `vm`, `builtins` and `trir` stay together in `mutsu` (§4 says why the further splits
are not taken now). #10779's direction continues inside it: subsystem state behind holder types,
`Interpreter` as the frame core. If a later holder needs only core types, it can move into
`mutsu-core` with its methods, which is how the evaluator would shrink further without trait
dispatch on the hot path.

### D8. Publication: `mutsu` on crates.io, the lower crates as its pinned dependencies

After the compiler move, the workspace publishes four crates under the workspace version
(ADR-20842 D4): `mutsu-syntax`, `mutsu-core`, `mutsu-compiler` and `mutsu`. All four names were
free on crates.io on 2026-12-17.

- **`mutsu` is the library people depend on.** Its embedding API (D9) follows semver from its
  first publication. While the version is `1.x`/`2.x` for the binary's sake (ADR-20842 D4), the
  rule for the library is the ordinary one: a breaking change to D9's API is a major version.
  If that couples the binary's version to library breaks too tightly, the library gets its own
  version line in the publication slice; the slice decides it with the maintainer.
- **The lower three are implementation crates.** `mutsu` depends on each with an exact
  requirement (`=X.Y.Z`), their crate docs say "an implementation detail of `mutsu`, no API
  guarantees", and their changes need no semver care. `mutsu-syntax` keeps ADR-21905 D9's
  supported RakuAST entry points with the same "explicitly unstable" status as today.
- **Size is guarded.** A CI step on `main` runs `cargo package --list` / `cargo package` for the
  four crates and fails when an archive passes 9 MiB, so the evaluator's growth is seen a release
  before it blocks one. Each crate's `include` list ships only its sources, its license and the
  data it compiles in (D9's core modules); `t/`, `roast/`, docs and benchmarks stay out. When the
  evaluator nears the limit, the answer is the next split (a holder moving to core, D7) or a
  request to crates.io for a raised limit, decided then.
- **Publishing is part of the release.** The `cut-release` skill gains the `cargo publish` of
  the four crates in dependency order, from the same tag and the same protected environment as
  the npm package. That skill change touches `.agents/` and the release workflow, so it waits for
  the maintainer's review (CODEOWNERS) like any release change. The first publication is done
  only when the maintainer asks for a release.
- **Features published as today**: the library's defaults stay empty (ADR-20842 D3); `native`
  (NativeCall FFI, line editing, the stack guard), `jit` and `wasm` are opt-in.

### D9. The embedding API

The supported surface is one module, `mutsu::embed`, re-exported at the crate root. Everything
else that is `pub` for the outer crates (`crash_report`, `native_exit_gate`, `profile_*`,
`dump_*`, `repl*`, `analysis`, `Value`, `Interpreter`'s many methods) is `#[doc(hidden)]` and
outside the guarantee; `mutsu-cli`, `mutsu-wasm` and `mutsu-lsp` keep using them.

- **`Raku` (the embedder's interpreter), built by `RakuBuilder`.** The builder sets: where output
  goes (collected and returned, or streamed to the process's stdout/stderr), program arguments
  (`@*ARGS`) and the program name, extra module search paths (the `-I` slot of the search order;
  it adds no search location of its own, per AGENTS.md), and where the bundled distributions
  live (D9's last point). It calls the process-level set-up the CLI now calls by hand
  (`gc_register_main_thread` on the building thread; `arm_stack_guard` with the `native`
  feature, which is idempotent).
- **Running code.** `run(source) -> Result<Output, Error>` and `run_file(path)`; one `Raku` keeps
  its state between calls, like `ReplSession`, so an embedder can define subs once and call them
  later. `Output` holds the collected stdout/stderr and the exit status (`exit` inside the
  program ends the run, not the host process).
- **Values crossing the boundary.** `call(name, args) -> Result<RakuValue, Error>` calls a
  routine the program declared. `RakuValue` is an owned, plain Rust enum (`Nil`, `Bool`, `Int`
  (big integers included), `Num`, `Rat`, `Str`, `List`, `Hash`, `Other { type_name, raku }`)
  converted at the boundary. The NaN-boxed GC `Value` never appears in the supported API: its
  layout and the cycle collector's invariants change too often to promise, and a GC object held by
  host code would be a root the collector does not know.
- **Errors.** `Error` carries the message, the exception's type name (`X::AdHoc`, ...), the
  source position when there is one, and whether it was a compile error, a runtime exception or
  an `exit`.
- **Threads.** A `Raku` is `Send` but not `Sync`, as `Interpreter` is today (the worker cue
  already moves forked interpreters to worker threads): a host can move it to another thread and
  uses it from one thread at a time; a host that wants parallelism builds one per thread. The
  slice adds a test that a `Raku` moved after construction still takes part in the GC's
  stop-the-world rendezvous correctly. Raku-level threads (`start`,
  `Promise`, `Supply`) work inside a run as they do in the binary.
- **Non-executing checks.** `mutsu::embed::check(source) -> Vec<Diagnostic>`, today's
  `analysis::check`, which runs no code (docs/security.md), for hosts that validate before
  running.
- **The core modules travel with the crate.** `modules/Rakudo-Core` (248 KB) is compiled into
  `mutsu` and served by a read-only, built-in repository at the place in the search order where
  the bundle is today, so `use Test` and `use NativeCall` work in an embedder with no files on
  disk. The other bundled distributions (~3.4 MB of `modules/`) stay on disk: the builder's
  `bundle_dir(path)` names them, and the binary keeps finding them next to itself. Without
  `bundle_dir` an embedder gets no on-disk bundle, never one found through `MUTSU_BUNDLE_DIR` or
  the executable's location (those stay the binary's behaviour). The binary serves
  `Rakudo-Core` from the same built-in repository, so both read one copy; whether the on-disk copy
  is still installed is decided in slice 4. The publication slice checks
  how module precompilation keys a module that has no file path and picks the key
  (`mutsu:core/<path>` plus the crate version).

The API is small on purpose: it covers "run Raku code from Rust and get the result", which is
what a host needs first. Calling into Raku objects (methods on returned objects, passing Rust
callbacks to Raku) is left out of the first version and added later as a minor version.

## 3. Consequences

- The compiler enforces three layers: the value model cannot name the compiler or the evaluator,
  and the compiler cannot run code. `check-layer-deps` shrinks to whatever stays inside the
  evaluator.
- Release and profiling builds after an edit in the evaluator reuse `mutsu-core` and
  `mutsu-compiler` (~195k of ~965k lines, ~20%). The saving is measured and reported in the move
  PRs; it is the build every perf A/B waits on. An edit in `mutsu-core` still rebuilds
  everything above it.
- The debug edit loop does not get faster (§1: ~30 s wherever the edit is). Cold CI builds do
  about the same work; crate pipelining may shorten wall time a little on multi-core runners,
  which the move PR reports from CI.
- `cargo test -p mutsu-core` / `-p mutsu-compiler` run their unit tests without building the
  evaluator.
- Run time should not change; D4 has to show it before a move merges. If thin LTO is needed, the
  release build gets slower at link time; the PR states by how much.
- About 4,800 items become `pub` in the lower crates. They are published, but documented as
  implementation details and pinned exactly by `mutsu`, so they carry no semver duty. Rustdoc of
  the workspace grows; the hourly rustdoc job on `main` (#22079) covers the new crates.
- A Rust program can `cargo add mutsu` and run Raku with `use Test` working and no files on
  disk. In exchange the project takes on a semver promise for `mutsu::embed` only: a change there
  is reviewed as an API change, and a breaking one is a major version (D8).
- Each release publishes four crates; a failed upload in the middle leaves the lower crates
  published without `mutsu`, which the next patch release fixes (crates.io versions cannot be
  replaced). The evaluator's archive has ~1.2 MB of headroom; the size guard shows when it runs
  out.
- Open PRs that touch moved files may need a merge from `main` after each move PR.

## 4. Alternatives considered

- **Move the evaluator out into `crates/mutsu-eval` and keep `mutsu` as a facade.** It reads
  more literally as "the evaluator in its own crate", but no consumer wants `mutsu` without the
  evaluator (`mutsu-lsp`'s `analysis::check` compiles and runs BEGIN), ADR-20842 D1 makes the
  root package the interpreter library, and it would move ~765k lines and rewrite the paths of
  every open PR for no new boundary. Rejected; the evaluator becomes its own crate by everything
  else leaving `mutsu`.
- **Split `runtime` and `vm` into separate crates.** Blocked by the inherent-impl rule: ~1,500
  `impl Interpreter` blocks would become trait methods, and the VM's 1,541 calls into `runtime`
  would go through generics (no compile-time saving, since they monomorphize in the upper crate)
  or `dyn` (a cost on the hottest path). Rejected.
- **`builtins` as its own crate below the evaluator, behind a host trait.** It would need a
  `dyn` trait of ~400 `Interpreter` methods and turns 650 calls from `runtime` into a crate
  boundary; 44k of its 95k lines use `Interpreter` directly. A large trait for ~10% of the crate.
  Rejected for now; the numeric and string primitives that need no `Interpreter` move down where
  the compiler needs them (D3).
- **`mutsu-core` and `mutsu-compiler` as one crate.** One crate fewer to publish, but "the
  compiler cannot reach the evaluator or the value model's internals beyond their API" would stay
  a convention inside it, and a compiler edit would rebuild the value model in release builds.
  Rejected; the split costs one more `Cargo.toml`.
- **Publish one crate and ask crates.io for a raised size limit** (ADR-20842 D5's other option).
  The limit is raised at crates.io's discretion, and the crate already passes 10 MiB by ~1.1 MB.
  The split is wanted anyway; a raise stays the fallback of D8 if the evaluator alone outgrows the
  limit.
- **`Value` (or a handle to it) in the supported API.** Richer interop (calling methods on
  returned objects without conversion), but it promises the NaN-box layout and the cycle
  collector's rooting rules to every embedder. Rejected for the first version; a rooted handle
  type can be added later without breaking D9.
- **Compile every bundled distribution into the crate.** `modules/` is ~3.6 MB (0.5 MB gzip):
  it would fit today but eats half the headroom and ties library releases to battery updates.
  Only `Rakudo-Core`, which ordinary programs (`use Test`) need, is built in; the rest is named
  with `bundle_dir`.
- **Keep one crate and rely on the ratchet.** The lower-layer ratchet already gives most of the
  structure, but no build caching and no compiler-enforced boundary, which is what the maintainer
  asked for. Rejected.

## 5. Open questions

- Whether thin LTO is needed (D4): decided by the A/B in the core move PR.
- Where `trir::compile` lives (D3): decided by its edge count in the compiler slice.
- Crate names: `mutsu-core` and `mutsu-compiler` are working names; renaming before the move PR
  costs nothing. The embedding type names (`Raku`, `RakuBuilder`, `RakuValue`) likewise until
  slice 4 publishes them.
- Whether the library keeps the binary's version line or gets its own (D8), decided with the
  maintainer in the publication slice.
- The precompilation key of a built-in core module (D9), decided in slice 4.
