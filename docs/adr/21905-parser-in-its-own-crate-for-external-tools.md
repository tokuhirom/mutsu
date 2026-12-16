# ADR-21905: The tokenizer, parser and RakuAST frontend in their own crate (`mutsu-syntax`) for external tools

- **Status**: Accepted (Amendment 1 accepted 2026-12-16)
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21905](https://github.com/tokuhirom/mutsu/issues/21905)
- **Related**: [#20734](https://github.com/tokuhirom/mutsu/issues/20734) (the request) /
  [#20733](https://github.com/tokuhirom/mutsu/pull/20733) (a RakuAST JSON dump),
  [ADR-20842](20842-crate-layout-library-and-thin-outer-crates.md) (crate layout; D5 named this
  split), [#10779](https://github.com/tokuhirom/mutsu/issues/10779) /
  [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) (layering ratchet, upward
  calls through traits),
  [ADR-17558](17558-compile-time-use-loads-in-the-program-interpreter.md) (the compile-time
  loader seam), [ADR-15762](15762-slangs-by-execution.md) (the slang host),
  [ADR-0011](0011-rakuast-model-layer-and-phasing.md) /
  [ADR-10723](10723-rakuast-is-the-frontend-ir.md) (the RakuAST model and frontend IR),
  [ADR-12026](12026-precomp-hit-loads-from-facts-and-decodes-lazily.md) (compiled bodies decoded lazily)

## 1. Context

[cccc](https://github.com/moznion/cccc) measures cognitive and cyclomatic complexity across many
languages. Every language adapter in it links its parser in-process. Its maintainer asked on
#20734 for mutsu's tokenizer and parser to be usable as an independent library, so that a Raku
adapter can follow the same shape, and said breaking API changes in mutsu are acceptable to them.
An external command (`mutsu --dump-rakuast-json`, #20733) was offered first and works (about
10 ms a file), but it does not fit cccc's adapter model.

Linking the whole library today works, but costs the embedder the whole interpreter: ~1.2M lines
of Rust to build and about 32 MB added to cccc's binary (measured in #20734). ADR-20842 made the
library's default features empty, which drops the JIT, NativeCall and jemalloc but not the
interpreter itself.

The parser side (`ast`, `parser`, `rakuast`: ~207k lines) cannot be cut out as it is. Following
`crate::` paths transitively from those three modules reaches 124 of the library's top-level
modules, i.e. all of it (measured 2026-12-13 on `main`). The edges that pull the rest in fall
into seven groups:

1. **The AST stores runtime values, and the runtime uses that.** The parser builds
   `Expr::Literal(Value)` with `Value::str` / `Value::int` / `make_rat` / `Value::package`
   (`ast` names `value` 42 times, `parser` 329 times). Separately, the runtime and the VM use
   `Expr::Literal` as a carrier for arbitrary runtime values in ASTs they synthesize: 110 sites in
   62 files under `src/runtime` and `src/vm` (e.g. a primed named parameter's default in
   `runtime/methods_signature.rs`, operator and regex interpolation helpers), some of them read on
   every call. `Value` is the NaN-boxed, reference-counted GC value (`value` + `gc`, ~71k lines),
   which reaches the runtime.
2. **The AST caches compiled code.** `ParamChunks` holds `CompiledDeclExpr`s
   (`src/ast.rs`), `FunctionDef.compiled` holds `Arc<RoutineBody>` read through
   `FunctionDef::compiled_fn` on the routine call path (ADR-12026), and about 60 sites outside
   `ast` read or fill these slots. Their types live in `opcode` / `compiled_lazy`.
3. **Parse errors carry exception objects.** The parser builds `X::*` instances
   (`Value::make_instance(Symbol::intern("X::Syntax::..."), attrs)`) and stores them in
   `RuntimeError.exception`.
4. **Raku runs code while it parses.** `use` loads modules (`compile_time_loader`, already a
   trait seam per ADR-17558), slangs run productions (`slang_link`, already a seam per
   ADR-15762), and BEGIN-time declarations (`constant`, variable traits, `begin_at_parse`,
   `begin_declares`, `begin_var_traits`) create containers (`Gc::new(ContainerCell::new(..))`)
   and evaluate expressions. In several of these the parser then **reads** the resulting value
   to decide how to go on (a BEGIN-time constant's value, a module's loaded exports, a slang's
   answer, a type name folded to a type object in `core_type_fold`).
5. **RakuAST is inside the parse.** ADR-10723 made the RakuAST model the frontend IR, and the
   parser calls into it throughout: every entry point ends in `rakuast::frontend::finish_unit`
   (four call sites in `src/parser/mod.rs`), and 83 call sites mid-parse lower through it
   (`nested_methods`, `sections`, `signature_expand`, `slang_bridge`, `compound`, `list_infix`,
   expression-assign lowering, ...). Those 12 entry submodules reach 247 of the 308 files under
   `src/rakuast` (~72k of ~84k lines). The RakuAST tree itself holds `Value`s (node fields,
   `NodeOrigin` resolutions and meta-objects; `rakuast` names `value` 364 times, 292 of them in
   that reached part).
6. **RakuAST is also a runtime object.** `Str.AST` returns nodes as Raku objects
   (`ValueView::RakuAst`, used in 128 files of `src/rakuast`), their methods and accessors
   (`model_methods`, `accessors`), resolutions (`resolve`), views, and EVAL of a user-built tree.
   This part serves the runtime, not the parse.
7. **Helpers in the wrong layer.** `env::LEX_SELF` and `env::sigiled_scalar_name`,
   `builtins::arith_div` (allomorph literals), `runtime::regex_parse::validate_regex_structurally`,
   `opcode` items in `ast`, and leaf modules that sit between (`symbol` names `env` 15 times,
   `token_kind` names `builtins`, `regex_tree` names `runtime` 73 times).

The existing ratchet (`scripts/check-layer-deps.py`) counts only references from the lower layers
to `runtime` / `vm` / `compiler` / `builtins`. It treats `value`, `gc`, `env` and `opcode` as lower
layers, so it does not see groups 1, 2, 3, 5 and 6 at all.

## 2. Decision

### D1. A crate `crates/mutsu-syntax` holds the tokenizer, the AST, the parser and the RakuAST frontend

It owns `token_kind`, `symbol` (the interner), `ast`, `ast_visit`, `parser`, `regex_tree` /
`regex_syntax` (the regex AST, without its runtime compilation), operator precedence and the
other leaf tables the parser needs, source positions and parse diagnostics, **and the RakuAST
frontend**: the node tree, the lowering the parser calls mid-parse, and `finish_unit` (D5). It
does **not** depend on `mutsu`. The library `mutsu` depends on it and re-exports what its own
code and the outer crates use (`pub use mutsu_syntax::ast;`), so `crate::ast::Expr` paths inside
the library keep working during the move and are rewritten at leisure.

`mutsu-syntax` has no dependency on `value`, `gc`, `env`, `opcode`, `compiled_lazy`, `runtime`,
`vm`, `compiler` or `builtins`. Its third-party dependencies are whatever the parser itself uses
(`num-bigint`, Unicode tables); it adds none of the interpreter's.

### D2. Literals the parser reads are `Literal`; values the host puts in an AST are `HostValue`

`Expr::Literal` takes a `mutsu_syntax::Literal`: an enum of what source text can spell as a
constant (`Int` small and big, `Rat` / `FatRat`, `Num`, `Complex`, `Str`, allomorphs, a type
object by name, `Nil`, `Bool`, `Whatever`, ...). Parse-time folding that produces a `Value` today
(`core_type_fold`, allomorph arithmetic) produces a `Literal`, with the arithmetic it needs moved
down. The compiler turns a `Literal` into a `Value` once, when it emits the constant into the
constant pool (`impl From<&Literal> for Value` lives in `mutsu`).

A second variant, `Expr::Host(HostValue)`, carries a value the host put into a tree it built or
rewrote (group 1's 110 runtime sites move to it). `HostValue` is an opaque word (`NonZeroU64`
bits) plus a `&'static HostVtable` (clone and drop) **held by each instance**, not a global:

- `mutsu_syntax` is a public crate and `#[doc(hidden)]` is not access control, so every way to
  make a `HostValue` from bits is an `unsafe fn` whose contract is written on it: the bits must
  be one owned reference that the given vtable's `clone` / `drop` accept, the payload must be
  `Send + Sync`, and ownership passes to the `HostValue`. `mutsu`'s accessor that reads a
  `Value` back carries `debug_assert!(ptr::eq(vtable, &MUTSU_VTABLE))`. Safe code outside `mutsu` cannot reach undefined behaviour through it.
- `mutsu` moves a `Value`'s ownership into the bits and back through explicit methods on the
  `Value` side (`Value::into_bits(self) -> NonZeroU64`, which forgets `self`, and
  `unsafe Value::from_bits`), never by `transmute`: neither `Value` nor `NanBox` is
  `repr(transparent)`, so their layout is not guaranteed to be a `u64`. A borrowed read builds
  a `ManuallyDrop<Value>` from the bits and lends it out, which costs what reading
  `Expr::Literal(Value)` costs today, with no conversion, no allocation and no refcount
  traffic. The invariant, stated next to that code: **at most one owned `Value` exists for a
  given set of owned bits at any time** (a read never produces an owned `Value`; `clone` goes
  through the vtable).
- `HostValue` is `Send + Sync` only because `Value` is: `mutsu` places a static assertion
  (`const _: fn() = || { fn ok<T: Send + Sync>() {} ok::<Value>(); };`) next to its vtable, so
  the day `Value` stops being `Send + Sync` the build fails instead of `HostValue` lying.
- `HostValue` (like `HostSlot`, D3) is not traced by the cycle collector, exactly as an
  `Expr::Literal(Value)` in the AST is not traced today.

The parser never creates `Expr::Host`; a tree from a non-executing parse contains none.

Every site that reads a literal on a hot path today is checked to read either the constant pool
(compiled code) or `Expr::Host` (host-built trees), never a `Literal` converted per execution.
The slice that does this (D8 slice 3) does not merge without a callgrind A/B, following the
`perf-tuning` skill's cold/warm procedure, on the benchmark suite and on a micro-benchmark of
each per-call read site it touches; the bar is the project's usual "no regression beyond noise".

The AST serializer (`precomp_codec`) keeps encoding the AST; its literal case changes and
`Expr::Host` is not serializable: a tree holding one is not written to the cache (the
slice first checks where host-built trees can reach the serializer today). The precompilation
cache format version is bumped once in that slice.

### D3. Compiled-code caches on AST nodes become erased host slots

`ParamChunks`' compiled chunks and `FunctionDef.compiled` keep their place on the node (moving
them to a side table would add a hash lookup to every routine call). Their type becomes
`HostSlot`, a safe `Option<Arc<dyn Any + Send + Sync>>` that the syntax crate only clones, drops
and skips in the serializer. `mutsu` stores `RoutineBody` / `CompiledDeclExpr` in it and reads
them back with `downcast_ref` through a typed accessor. `FunctionDef::compiled_fn` keeps its
signature as a method on the `mutsu` side (an extension trait), so its ~60 users do not change.

This adds a `TypeId` compare per read compared with today's typed field. The slice merges only
with a callgrind A/B on the routine call path (a call-heavy benchmark and a micro-benchmark). If
that A/B shows the compare, the accessor may switch to an unchecked downcast
(`downcast_ref_unchecked` once stable, or a pointer cast with a `// SAFETY:` comment and a
`debug_assert!` on the `TypeId`), which needs no `unsafe impl`. A design that stores a raw
pointer in `HostSlot` would need `unsafe impl Send`/`Sync`, which AGENTS.md's trust-boundary
rules say never to add; it is not part of this decision and would need the user's explicit
approval as an exception. A side table keyed by node identity (a hash per call) is rejected.

### D4. Parse errors are data; the runtime makes the exception object

The parser reports a `CompileError { class: Symbol, attrs: Vec<(Symbol, Literal)>, pos, ... }`
(`class` is the `X::*` type name). The runtime turns it into the `X::*` instance where it turns a
parse failure into a Raku exception today. Messages and positions do not change; the tests that
compare `X::*` attributes are the guard.

### D5. RakuAST: the frontend moves with the parser, the runtime object model stays

The parser cannot leave its frontend behind (group 5): a crate that stopped before
`finish_unit` would have to replace 83 mid-parse lowering calls with hooks, and its output (a
half-lowered tree) would be a shape nobody else uses. So `src/rakuast` is cut in two:

- **frontend → `mutsu-syntax`**: the node tree (`RakuAstNode`, classes, fields), the lowering
  the parser calls, `finish_unit`, and the AST-to-RakuAST conversion and its constructor-form
  and JSON renderings (#20733). Node fields that hold values today hold `Literal`, child nodes or
  `HostValue`; `NodeOrigin`'s resolution and meta-object values become `HostValue`s (or a
  side table in `mutsu` keyed by node, where the slice finds that cheaper).
- **object model → stays in `mutsu`**: `ValueView::RakuAst` wrapping, `model_methods`,
  `accessors`, `resolve`, the views, EVAL of a user-built tree.

This keeps ADR-10723's decision that RakuAST is the frontend IR: the IR moves with the frontend.
The cut is the largest slice; the D7 ratchet lists the frontend files and counts their edges into
the object model, so it can be done in many small PRs.

Because RakuAST comes with the first crate, an external tool can consume either the internal AST
(through `ast_visit`) or the RakuAST tree / JSON from the start.

### D6. Parse-time execution goes through one host trait the syntax crate defines

`mutsu-syntax` defines a `ParseHost` trait that merges the existing seams (`CompileTimeLoader`,
the slang link) with the BEGIN-time operations the parser performs (declare a constant or a
BEGIN-initialized variable, apply a variable trait, evaluate a BEGIN expression). Values cross it
as `HostValue`s or `Literal`s. Where the parser reads a value to decide how to go on (group 4),
the trait has a **query method** for that decision (e.g. "is this BEGIN constant a type object,
and which", "which names does this loaded module export, as what kind of symbol", "does the
slang claim this production") rather than handing the parser the value; the slice enumerates
those reads first. The interpreter implements the trait and is pushed for the extent of a
compiling parse, exactly as `LoaderGuard` is today.

With no host pushed, the parse is the existing non-executing one (`NoExecuteGuard`, #11212): a
`use` falls back to the static export scan and a slang `use` leaves the ordinary grammar. That is
the only mode an external tool sees, and it is fail-closed by construction, because the syntax
crate has no way to run code.

### D7. A ratchet guards the boundary before anything moves

`scripts/check-layer-deps.py` gains a second boundary: the files listed for `mutsu-syntax` (D1,
including the RakuAST frontend files of D5) may not name any module outside that list. Its
per-file counts start at today's values in a second baseline and may only fall, so every slice
shrinks it and nothing new adds to it. The physical move happens when that baseline is empty.

### D8. Order of the work

Each slice is one or more PRs that pass the full gate and change no behaviour:

1. The D7 ratchet, its file list and baseline.
2. Group 7: move the misplaced helpers down (`LEX_SELF`, `arith_div` for literals, the regex
   structural check, the `symbol` / `token_kind` / `regex_tree` edges).
3. D2: `Literal` and `Expr::Host`, conversion into the constant pool, precomp format bump;
   callgrind A/B gate.
4. D3: compiled caches as `HostSlot`; callgrind A/B gate on the call path.
5. D4: parse errors as data.
6. D6: enumerate the parser's value reads, then the `ParseHost` trait absorbing
   `CompileTimeLoader` and the slang link.
7. D5: cut `src/rakuast` into frontend and object model (several PRs).
8. The move: create `crates/mutsu-syntax`, move the files, re-export from `mutsu`, add the D9
   public API. Measure and report the size of a binary that links only `mutsu-syntax` and parses
   a file.

**Schedule.** The work does not wait for v2.0 (2026-12-25), but merges from 2026-12-23 JST are bug
fixes only. Slices 1 and 2 are small and realistic before 2026-12-22. Slices 3 onward touch
hundreds of sites and slice 3 bumps the precompilation format, so any of them that would still be
open when the freeze starts waits until after the release rather than being rushed in.

### D9. The public API is small and explicitly unstable

`mutsu-syntax` exposes, as its supported entry points:

- `parse(source, &ParseOptions) -> Parsed` (non-executing; recovering mode as the language server
  uses it), returning the statements, diagnostics and source positions;
- the AST types and the `ast_visit::Visit` trait to walk them;
- `to_rakuast` and the RakuAST JSON dump.

Everything else it makes `pub` for `mutsu`'s sake (the host vtable, `HostValue`, `HostSlot`,
`ParseHost`) is `#[doc(hidden)]`. The API follows ADR-20842 D1: unstable, changes without
deprecation, depended on by git revision. The crate shares the workspace version (ADR-20842 D4).

The parser is not yet panic-free and can overflow the stack on deep input. The crate documents
that a caller should parse on a thread with a large stack (it provides the helper `mutsu`'s
`arm_stack_guard` uses today) and catch panics, as `mutsu::analysis::check` does.

## 3. Consequences

- An external Rust tool depends on `mutsu-syntax` alone and gets a parser and a RakuAST tree with
  no interpreter, no GC and no way to execute code. The expected cost is the parser side
  (~200k lines), not the whole interpreter; the real binary size is measured in slice 8.
- The non-executing parse is what a tool gets. Its known limits stay: a type exported by a module
  is not known without loading it (`when X::Foo { }` reads `X::Foo` as a call), and a slang's
  syntax is not parsed.
- Literals are converted to `Value`s once, at constant-pool emission; host-built trees keep
  carrying `Value`s at the same cost through `HostValue`; compiled bodies stay on the node. Run
  time should not change, and slices 3 and 4 have to show that with callgrind before they merge.
  Precompiled caches are invalidated once (slice 3).
- The syntax crate compiles in parallel and is cached separately: an edit in the runtime no longer
  rebuilds the parser. An edit in the parser still rebuilds everything above it.
- `mutsu` gains a small amount of unsafe code (`Value::from_bits` and the `HostValue`
  constructors), confined to one module with `// SAFETY:` comments and the one-owner invariant of
  D2. `mutsu-syntax`'s own API stays sound for safe callers: the only way to put bits in a
  `HostValue` is an `unsafe fn`. `HostSlot` adds no unsafe code and no `unsafe impl`.
- ADR-20842 D5's publication question becomes easier: the syntax crate is a natural first crate to
  publish, though publication remains a separate decision.
- The language server keeps linking `mutsu` (it needs `mutsu::analysis`), but could later depend on
  `mutsu-syntax` for the parts that only parse.

## 4. Alternatives considered

- **A Cargo feature `parser-only` on `mutsu`.** It is what was asked for literally. A feature can
  drop code, but the parser names `Value`, the GC, compiled code and the runtime directly (§1), so a
  feature-gated build would either not compile or keep most of the interpreter. Removing those
  edges is the same work as D1-D6, and a crate boundary keeps them removed where a feature would rot
  unless CI built it separately. Rejected in favour of the crate.
- **Stop the crate before RakuAST** (output a pre-`finish_unit` tree, turn the 83 mid-parse calls
  into hooks). Rejected in D5: the hooks would be as many as the calls, the output would be an
  intermediate shape, and it would contradict ADR-10723.
- **One global host vtable installed at startup.** A second install, or a `HostValue` read with
  no install, would be a soundness hole in a public crate; a per-instance `&'static` vtable has
  neither problem and costs one pointer per `Expr::Host`, which is rare. Rejected.
- **Keep `Value` in the AST behind a generic parameter** (`Expr<V>`). Avoids the vtable, but makes
  every AST type and the ~1M lines that name them generic. Rejected.
- **Keep the external command (#20733) only.** Smallest maintenance surface and fail-safe against
  panics, but does not fit cccc's adapter model, which the requester maintains.
- **Ask embedders to link `mutsu` and rely on the linker to drop the rest.** Parse paths reach the
  interpreter through BEGIN-time evaluation and exceptions, so dead-code elimination keeps most of
  it (the 32 MB measured on #20734 is with this).
- **A stable facade (`fn(&str) -> Json`) instead of exposing the AST.** Rejected for now for the
  same reason as in ADR-20842: the requester accepts an unstable API; the JSON dump is still part
  of D9.

## 5. Open questions

- Which tree cccc wants to consume (internal AST through `ast_visit`, or RakuAST / JSON). Both
  arrive in slice 8; the answer decides which one gets documented and tested first.
- Whether `mutsu-syntax` gets its own `0.x` version (ties into ADR-20842 §5).
- For `NodeOrigin`'s runtime facts, `HostValue` on the node or a side table in `mutsu`: decided in
  slice 7 by measurement.

## Amendment 1 (2026-12-16): RakuAST is the public tree

**Status**: Accepted (maintainer, 2026-12-16 12:53 JST).

**Change to D9.** The supported entry points of `mutsu-syntax` are:

- `parse(source, &ParseOptions) -> Parsed` (non-executing, recovering), returning the
  **RakuAST** tree (`RakuAstNode`), its diagnostics and source positions;
- the RakuAST node types and a walk over them;
- the RakuAST JSON rendering (the shape of [#20733](https://github.com/tokuhirom/mutsu/pull/20733):
  each node as the constructor call Rakudo's `.AST.raku` writes for it, with `line`/`from`/`to`).

mutsu's internal AST (`ast::Stmt` / `ast::Expr`) and `ast_visit` stay `pub` only for `mutsu`'s
own use and are `#[doc(hidden)]`, like `HostValue`, `HostSlot` and `ParseHost`. They are not a
supported way in; an external tool that reaches them gets no notice when they change.

This also answers §5's first open question.

**Why.** The maintainer asked whether handing tools RakuAST is the more natural choice
(2026-12-16), and it is:

- RakuAST is the tree Raku itself defines (Rakudo's `.AST`), so a tool reads a structure that is
  documented by the language, not by mutsu's internals. #20733 already matches Rakudo's
  `.AST.raku` text on 107 of the 131 sampled files Rakudo could parse.
- mutsu's internal AST is shaped by the interpreter's needs (the BEGIN replays and `Expr::Host`
  of D2, lowering marks, compiler-only nodes) and keeps changing. Exposing only RakuAST leaves it
  free to change.
- It costs almost nothing extra: D5 already moves the RakuAST frontend (node tree, lowering,
  `finish_unit`, the AST-to-RakuAST conversion and its JSON rendering) into the crate, because the
  parser calls it mid-parse. The extra work is the public `parse` returning RakuAST and the JSON
  entry point.
- The requester (cccc, [#20734](https://github.com/tokuhirom/mutsu/issues/20734)) said walking
  mutsu's AST was "good enough for now" and switching to RakuAST later is fine, so leading with
  RakuAST does not block them.

**What does not change.** The order of D8, the boundary ratchet (D7) and slices 3–7 are the same.
Slice 8 documents and tests the RakuAST entry points instead of `ast_visit`, and measures the
binary of a program that parses a file and prints the RakuAST JSON.

**Consequence.** Whatever the non-executing parse cannot express in RakuAST is not visible to a
tool (§3's known limits stay: a module's exported types are unknown without loading it, a
slang's syntax is not parsed). Nodes mutsu cannot yet convert are reported the way #20733 does.
