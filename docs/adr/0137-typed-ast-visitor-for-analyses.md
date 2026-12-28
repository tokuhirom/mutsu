# ADR-0137: AST analyses walk the AST through one typed visitor, never its serialized form

- **Status**: Accepted (implemented: every read-only analysis walker is on the visitor; the
  walkers left are code generation, spines and by-design partial walks, each with its reason in
  an `ast-walkers: allow` comment — see "Implementation status")
- **Date**: 2026-10-01
- **Related**: [#10441](https://github.com/tokuhirom/mutsu/issues/10441),
  [ADR-0113](0113-frame-lexical-inner-subs.md) (frame-lexical proof),
  [ADR-10499](10499-mutable-typed-ast-visitor.md) (the mutable `VisitMut` for rewriting passes)

## Context

Four compile- and registration-time analyses answered yes/no questions about a subtree by
serializing it with `serde_json` and walking or grepping the JSON: the frame-lexical proof
(`compiler/frame_lexical_ast_scan.rs`, `frame_lexical_routines.rs`), the parameterized-role
"does this statement mention a role parameter?" check
(`runtime/registration_role_body_lexical.rs`) and TRIR inlining's "does this body mention
`return`?" (`trir/compile/inline.rs`).

That allocated a full JSON copy of the subtree per question, and it could not tell an identifier
from a string literal with the same text: `say "EVAL"` disqualified a routine from the
frame-lexical treatment, `my constant X is export = "T"` deferred a declaration in `role R[::T]`
to composition, and `say "return"` stopped an inline. The JSON shape was also an untyped,
implicit contract with the AST definition: a renamed variant silently changed every answer.
Besides those, about seven hand-rolled walkers each recurse over the AST in their own way.

## Decision

`src/ast_visit/` holds one read-only visitor, `trait Visit`, with hooks `visit_stmt`,
`visit_expr`, `visit_param`, `visit_regex_node` and `visit_name`, and the matching `walk_*`
functions that supply the default recursion.

1. **Exhaustive walks.** Every `walk_*` function destructures every variant with every field
   named — no `_ =>` arm, no `..` rest pattern — so adding an AST variant or field is a compile
   error in the walker rather than a silent miss in every analysis.
2. **Typed names.** Every string field that holds an identifier is reported through
   `visit_name(name, NameKind)`, where `NameKind` says what position it is in (call, sub
   declaration, `&name`, `$name`, type, method, trait, module, label, operator, regex name,
   source text compiled later, symbolic lookup, ...). Literal data — string literals, hash and
   named-argument keys, `tr///` tables, messages, version strings — is never reported.
3. **New analyses use it.** An analysis that needs to inspect a subtree implements `Visit`
   instead of serializing the AST or writing another recursive walker. `serde_json` stays for real
   JSON I/O only (META6.json, the profiler report, the wasm bridge, the precomp format).

The visitor is not mutable (`VisitMut`): no analysis that motivated it rewrites the tree, and a
rewriting pass has different needs (ownership, re-validation of `ParamCode`). A mutable variant is
a separate decision when the first rewriting pass wants one.

## Consequences

- The four serde-based analyses run without allocating a copy of the tree, and string literals no
  longer flip their answers (pinned by unit tests next to each analysis and by
  `t/modules/import-export/param-role-body-exported-class-and-constant.t`).
- Positions that name code by text compiled later (`s///` replacements, regex code-block text)
  are reported as `NameKind::Source`; analyses treat a whole-word occurrence in them as a mention,
  which is stricter than the old exact-leaf comparison.
- The remaining hand-rolled walkers are ported onto the visitor (see below), so a variant is
  never handled by one walker and silently skipped by another.

## Implementation status

- **Slice 1** (#10441): `src/ast_visit/`; the four serde-based analyses ported.
- **Slice 2**: `scripts/check-ast-walkers.py` (`make check-ast-walkers`, part of `make checks`)
  counted recursive `Stmt`/`Expr` walkers per file against a baseline file (a ban with reason
  comments since 2026-12-25). Ported: `parser/whenever_scope.rs`, `runtime/eval_routine_magicals.rs`,
  `runtime/undeclared_routines.rs`, the gather search in `parser/sink_warn.rs` (267 → 259).
  `NameKind::Attribute` split out of `Decl` (an attribute does not declare a routine).
- **Compiler/VM helpers** (#10468): the compile-time body scans (`let`/`temp` frame, `state`
  reset, succeed barrier, topic rebind, block-local `my`, heredoc scope, `return-rw`, non-Nil
  `return`, OTF gates, native-map classifier, implicit `@_`/`%_`, LSP outline) ported, 71 → 39 in
  the cluster; the shared "own scope" boundary is `compiler/scope_scan.rs` (since moved to
  `ast/scope_scan.rs`, #10779).
- **Runtime registration and run** (#10468): the private-method and undeclared-attribute checks,
  the END pre-installation, the `$=pod` declarant collection, the grep `last` probe, the module
  export/`state`-sub scans, the slang declarator facts and the static-`require` scan ported
  (15 walkers; 10 more annotated as spines, transforms or one-scope declaration scans);
  `$!x` is now rejected in every position rakudo rejects it, `@!x`/`%!x` too.
- **Parser-side analyses** (#10468): the `use`d-module declaration scans become one walk
  (`module_exports/decl_scan.rs`), plus the inline-package export scans, the `X::Syntax::NoSelf`
  checks and the `use lib` replay (16 walkers ported); every other parser-side row carries a note
  (lowering, spine, renderer, one-scope scan). `is export` is found at any depth, as rakudo
  exports it; off the package spine a lexical or non-exported declaration stays private.
- **Placeholders and declared names** (#10468): the placeholder collectors, the bare-vs-`$^name`
  ordering checks, the virtual-call check, routine-local name collection and the WhateverCode
  "mentions `$_`" check ported (25 → 5 in the cluster) onto one shared placeholder-scope walk in
  `ast/placeholders.rs`, driven by the ADR-0048 oracle; the remaining 5 are WhateverCode
  priming-scope operand walks and closure construction.
- **Shared spines** (#10468): the hand-written variable-key atom (`$x` → `x`, `@a`, `%h`), the
  lvalue/index-chain spines and "the last value statement of a block" are one implementation
  each (`ast/lvalue.rs`: `Expr::container_var_key`, `index_path`, `lvalue_root` with an explicit
  peel set; `ast/tail.rs`: `last_value_stmt`), 9 walker rows → 0 in their files. Unified rules
  fixed sigil-less `constant` element writes and a trailing `LEAVE`/`KEEP` in a block or closure.
- **Porting rule.** A ported walker descends into every child, which the old `_ =>` walkers did
  not. Each port is checked against `raku` for the positions it newly reaches: the sink-warning
  gather search, for one, must not enter a signature (rakudo does not sink-check a parameter
  default), which the port expresses by overriding `visit_param`.
- **Stays hand-rolled by design**: a walk that visits only some positions *because that is the
  semantics* (the sink-context propagation in `parser/sink_warn.rs`), and code generation
  (`compile_*`, TRIR, RakuAST conversion). Mutating walkers wait for a `VisitMut` decision.
- **EVAL-path slice**: the `EVAL` compile-time checks (`runtime/system_eval_names.rs`,
  `system_eval_vars.rs`, `eval_check.rs`, `system.rs`; 25 → 1 walker, the one left a `use lib`
  argument spine). The `EVAL` undeclared-routine check is now the mainline analysis in an
  `EVAL` mode; the undeclared-variable check keeps lexical scopes on a stack; the type checks
  keep the type captures (`::T`, role type parameters) in scope. The name, routine and type
  checks now judge nested bodies too, as rakudo does; the variable check still judges uses only
  in its old positions until it can see caller lexicals declared later (#10511).
- **Shared shape helpers** (#10468): non-visitor duplicates folded into one implementation each
  (−10 rows) — "a block's `}` ends the statement" now reads the position the brace parsers
  record (`parser/stmt_ending_brace.rs`) instead of two AST classifiers, `use lib` argument
  decoding is `use_lib_args`, and operator chains are `Expr::flatten_binary_chain` /
  `flatten_meta_chain` (`ast/chains.rs`).
- **Scope members** (#10468): the ~20 one-scope declaration scans that looked through
  `SyntheticBlock` by hand (14 one-level `flat_map` copies, 6 private recursions) share
  `ast::scope_members` (any depth; `unit module` and keep-a-bind-group-whole as explicit
  options) (120 → 109). A role body now keeps a bind group whole like a class body; a `sub
  EXPORT` scan no longer collects from an earlier bare block of the hook.
- **One copy of the walk** (2026-12-28): the `walk_*` functions take `&mut dyn Visit` /
  `&mut dyn VisitMut`, not a type parameter. As generics they were compiled again for each of
  about 110 visitors, which was 8% of the LLVM IR of the `mutsu` crate. A new `walk_*` function
  takes the trait object too; a default hook reaches it through `as_dyn()`.
- **`'ast` lifetime** (#10468): the trait is `Visit<'ast>` (hooks take `&'ast Stmt` etc.;
  `visit_name` stays `&str`), so an analysis collects borrows of the nodes it finds. The
  class body's nested-`has` collection became a visitor on it and now finds a `has` in any
  position below a method, in source order, as rakudo does (109 → 107).
- **Close-out** (#10468): the RakuAST converter's declared-name scan, the last read-only
  analysis left, is a visitor, so a type or constant declared in an `if` or loop body, a
  closure or a `do` block resolves like a top-level one (`t/rakuast/rakuast-declared-name-nested.t`).
  Every remaining baseline row carries a note: code generation (`compile_*`, TRIR, RakuAST
  conversion, declaration plans), single-path spines, parser lowerings and parse functions,
  shape matches and constant evaluators, renderers, and the by-design partial walks. The
  rewriting passes are on `VisitMut` ([ADR-10499](10499-mutable-typed-ast-visitor.md)).
  Count: 265 at the start of #10468 → 106.
