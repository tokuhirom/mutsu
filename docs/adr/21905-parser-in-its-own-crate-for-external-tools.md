# ADR-21905: The tokenizer and parser in their own crate (`mutsu-syntax`) for external tools

- **Status**: Proposed
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21905](https://github.com/tokuhirom/mutsu/issues/21905)
- **Related**: [#20734](https://github.com/tokuhirom/mutsu/issues/20734) (the request) /
  [#20733](https://github.com/tokuhirom/mutsu/pull/20733) (a RakuAST JSON dump),
  [ADR-20842](20842-crate-layout-library-and-thin-outer-crates.md) (crate layout; D5 named this
  split), [#10779](https://github.com/tokuhirom/mutsu/issues/10779) /
  [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) (layering ratchet, upward
  calls through traits), [ADR-17558](17558-compile-time-use-loads-in-the-program-interpreter.md) (the compile-time loader seam),
  [ADR-15762](15762-slangs-by-execution.md) (the slang host), [ADR-0011](0011-rakuast-model-layer-and-phasing.md) /
  [ADR-10723](10723-rakuast-is-the-frontend-ir.md) (the RakuAST model)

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
into five groups:

1. **The AST stores runtime values.** `Expr::Literal(Value)`, and literals are built with
   `Value::str` / `Value::int` / `make_rat` / `make_big_rat` / `Value::package`. `Value` is the
   NaN-boxed GC value (`value` + `gc`, ~71k lines), which in turn reaches the runtime. `ast`
   names `value` 42 times, `parser` 329 times.
2. **Parse errors carry exception objects.** The parser builds `X::*` instances
   (`Value::make_instance(Symbol::intern("X::Syntax::..."), attrs)`) and stores them in
   `RuntimeError.exception`.
3. **Raku runs code while it parses.** `use` loads modules (`compile_time_loader`, already a
   trait seam per ADR-17558), slangs run productions (`slang_link`, already a seam per
   ADR-15762), and BEGIN-time declarations (`constant`, variable traits, `begin_at_parse`)
   create containers (`Gc::new(ContainerCell::new(..))`) and evaluate expressions.
4. **The RakuAST model holds values.** `RakuAstNode`'s fields and `NodeOrigin` (resolutions,
   meta-objects) are `Value`s; `rakuast` names `value` 364 times. It is the layer `Str.AST` and
   EVAL use, so it serves the runtime as much as the parser.
5. **Helpers in the wrong layer.** `env::LEX_SELF` and `env::sigiled_scalar_name`,
   `builtins::arith_div` (allomorph literals), `runtime::regex_parse::validate_regex_structurally`,
   `opcode` items in `ast`, and leaf modules that sit between (`symbol` names `env` 15 times,
   `token_kind` names `builtins`, `regex_tree` names `runtime` 73 times).

The existing ratchet (`scripts/check-layer-deps.py`) counts only references from the lower layers
to `runtime` / `vm` / `compiler` / `builtins`. It treats `value`, `gc` and `env` as lower layers,
so it does not see groups 1, 2 and 4 at all.

The interpreter is still being restructured, and v2.0 is due 2026-12-25 with bug fixes only from
2026-12-23. The split is a sequence of mechanical moves, each of which can land on its own; none
of it has to wait for the release, and none of it has to land before it.

## 2. Decision

### D1. A crate `crates/mutsu-syntax` holds the tokenizer, the AST and the parser

It owns `token_kind`, `symbol` (the interner), `ast`, `ast_visit`, `parser`, `regex_tree` /
`regex_syntax` (the regex AST, without its runtime compilation), operator precedence and the
other leaf tables the parser needs, source positions and parse diagnostics. It does **not**
depend on `mutsu`. The library `mutsu` depends on it and re-exports what its own code and the
outer crates use, so `crate::ast::Expr` paths inside the library keep working during the move
(`pub use mutsu_syntax::ast;`), and are rewritten at leisure.

`mutsu-syntax` has no dependency on `value`, `gc`, `env`, `opcode`, `runtime`, `vm`, `compiler`
or `builtins`. Its third-party dependencies are whatever the parser itself uses (number types
such as `num-bigint`, Unicode tables); it adds none of the interpreter's.

### D2. The AST holds syntax-level literals, not `Value`

`Expr::Literal` takes a `mutsu_syntax::Literal`: an enum of what source text can spell as a
constant (`Int` small and big, `Rat` / `FatRat`, `Num`, `Complex`, `Str`, allomorphs, a type
object by name, `Nil`, `Bool`, `Whatever`, ...). The compiler turns a `Literal` into a `Value`
when it emits the constant (`impl From<&Literal> for Value` lives in `mutsu`, not in the syntax
crate). Parse-time constant folding that today produces a `Value` (`core_type_fold`, allomorph
arithmetic) produces a `Literal` instead, with the arithmetic it needs moved down.

The AST serializer (`precomp_codec`) keeps encoding the AST; its literal case changes, so the
precompilation cache format version is bumped once in that slice.

### D3. Parse errors are data; the runtime makes the exception object

The parser reports a `CompileError { class: Symbol, attrs: Vec<(Symbol, Literal)>, pos, ... }`
(`class` is the `X::*` type name). The runtime turns it into the `X::*` instance where it turns a
parse failure into a Raku exception today. Messages and positions do not change; the tests that
compare `X::*` attributes are the guard.

### D4. Parse-time execution goes through one host trait the syntax crate defines

`mutsu-syntax` defines a `ParseHost` trait that merges the existing seams (`CompileTimeLoader`,
the slang link) with the BEGIN-time operations the parser performs today (declare a constant or a
BEGIN-initialized variable with a value, apply a variable trait, evaluate a BEGIN expression).
Values cross it as opaque handles (`HostValue`, an index or boxed token the host interprets) or as
`Literal`s; the syntax crate never sees `Value`. The interpreter implements the trait, and is
pushed for the extent of a compiling parse, exactly as `LoaderGuard` is today.

With no host pushed, the parse is the existing non-executing one (`NoExecuteGuard`, #11212): a
`use` falls back to the static export scan and a slang `use` leaves the ordinary grammar. That is
the only mode an external tool sees, and it is fail-closed by construction, because the syntax
crate has no way to run code.

### D5. RakuAST: the converter stays in `mutsu` first, then a value-free node tree moves down

The RakuAST model (`src/rakuast`) is not part of the first crate. It is ~85k lines, holds `Value`s
in nodes and origins, and is used by `Str.AST` and EVAL. Once the parser is out, a second stage
makes the node tree value-free (fields as `Literal` or child nodes; resolutions, meta-objects and
other runtime facts in a side table keyed by node, kept in `mutsu`) and moves the AST-to-RakuAST
conversion and its JSON form (#20733) into `mutsu-syntax`. Until then an external tool reads
the internal AST through `ast_visit`.

### D6. The public API is small and explicitly unstable

`mutsu-syntax` exposes, as its supported entry points:

- `parse(source, &ParseOptions) -> Parsed` (non-executing; recovering mode as the language server
  uses it), returning the statements, diagnostics and source positions;
- the AST types and the `ast_visit::Visit` trait to walk them;
- after D5, `to_rakuast` and the RakuAST JSON dump.

Everything else it makes `pub` for `mutsu`'s sake is `#[doc(hidden)]`. The API follows ADR-20842
D1: unstable, changes without deprecation, depended on by git revision. The crate shares the
workspace version (ADR-20842 D4); a separate `0.x` stays open there.

The parser is not yet panic-free and can overflow the stack on deep input. The crate documents
that a caller should parse on a thread with a large stack (it provides the helper `mutsu`'s
`arm_stack_guard` uses today) and catch panics, as `mutsu::analysis::check` does.

### D7. A ratchet guards the boundary before the move

`scripts/check-layer-deps.py` gains a second boundary: the modules listed for `mutsu-syntax`
(D1) may not name any module outside that list. Its per-file counts start at today's values in a
second baseline and may only fall, so each slice of groups 1-5 shrinks it and nothing new adds
to it. The physical move to `crates/mutsu-syntax` happens when that baseline is empty.

### D8. Order of the work

Each slice is one PR that passes the full gate and changes no behaviour:

1. The D7 ratchet and its baseline.
2. Group 5: move the misplaced helpers down (`LEX_SELF`, `arith_div` for literals, the regex
   structural check, the `symbol` / `token_kind` / `regex_tree` edges).
3. Group 1 (D2): `Literal` in the AST, conversion in the compiler, precomp format bump.
4. Group 2 (D3): parse errors as data.
5. Group 3 (D4): the `ParseHost` trait, absorbing `CompileTimeLoader` and the slang link.
6. The move: create `crates/mutsu-syntax`, move the modules, re-export from `mutsu`. Measure and
   report the size of a binary that links only `mutsu-syntax` and parses a file.
7. D5: the value-free RakuAST tree and the JSON dump in `mutsu-syntax`.

Slices 1-6 give cccc a parser crate; slice 7 gives it the RakuAST shape #20733 experimented with.
Slices that are not merged by 2026-12-22 JST wait until after the v2.0 release (feature freeze).

## 3. Consequences

- An external Rust tool depends on `mutsu-syntax` alone and gets a parser with no interpreter, no
  GC and no way to execute code. The expected binary cost is that of the parser side
  (~200k lines before D5), not of the whole interpreter; the real number is measured in slice 6.
- The non-executing parse is what a tool gets. Its known limits stay: a type exported by a module
  is not known without loading it (`when X::Foo { }` reads `X::Foo` as a call), and a slang's
  syntax is not parsed.
- The compiler gains a `Literal` to `Value` conversion per constant, at compile time only;
  run time does not change. Precompiled caches are invalidated once (slice 3).
- Building the parser in its own crate lets cargo compile it in parallel with nothing else and
  cache it separately; an edit in the runtime no longer rebuilds the parser. An edit in the parser
  still rebuilds everything above it.
- ADR-20842 D5's publication question becomes easier: the syntax crate is a natural first crate
  to publish, though publication remains a separate decision.
- The language server keeps linking `mutsu` (it needs `mutsu::analysis`), but could later depend
  on `mutsu-syntax` for the parts that only parse.

## 4. Alternatives considered

- **A Cargo feature `parser-only` on `mutsu`.** It is what was asked for literally. A feature can
  drop code, but the parser names `Value`, the GC and the runtime directly (§1), so a
  feature-gated build would either not compile or keep most of the interpreter. Removing those
  edges is the same work as D1-D4, and a crate boundary keeps them removed where a feature would
  rot unless CI built it separately. Rejected in favour of the crate.
- **Keep the external command (#20733) only.** Smallest maintenance surface and fail-safe
  against panics, but does not fit cccc's adapter model, which the requester maintains.
- **Ask embedders to link `mutsu` and rely on the linker to drop the rest.** Parse paths reach
  the interpreter through BEGIN-time evaluation and exceptions, so dead-code elimination keeps
  most of it (the 32 MB measured on #20734 is with this).
- **Move RakuAST in the first crate.** It is the shape #20733 used, but its `Value`s would make
  the first crate wait for the largest group. Staged as D5 instead.
- **A stable facade (`fn(&str) -> Json`) instead of exposing the AST.** Rejected for now for the
  same reason as in ADR-20842: the requester accepts an unstable API, and a JSON dump (#20733) is
  still offered on top of the crate after D5.

## 5. Open questions

- Which tree cccc wants to consume first: the internal AST through `ast_visit` (available after
  slice 6) or the RakuAST JSON (after slice 7). This decides whether slice 7 is urgent.
- Whether `mutsu-syntax` gets its own `0.x` version (ties into ADR-20842 §5).
- Whether `Literal` should be the same type the compiler's constant pool keys on, or only the
  parser's output.
