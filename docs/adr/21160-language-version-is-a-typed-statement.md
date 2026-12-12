# ADR-21160: `use v6.X` is a typed statement, not a `use` of a "v6" pseudo-module

- **Status**: Proposed
- **Date**: 2026-12-12
- **Deciders**: Claude (lane:rakuast worker K1), for the maintainer's review
- **Issue**: [#21160](https://github.com/tokuhirom/mutsu/issues/21160) (reading (A), family 3 of [#15761](https://github.com/tokuhirom/mutsu/issues/15761))
- **Related**: [ADR-15761](15761-param-placeholders-are-typed.md) (family 1), [ADR-17198](17198-write-through-call-spellings-have-one-definition.md) (family 2),
  [ADR-10723](10723-rakuast-is-the-frontend-ir.md), [ADR-15334](15334-stage-2-parser-builds-typed-rakuast-nodes.md) Amendment 4

## 1. Context

The parser read `use v6.d` into `Stmt::Use { module: "v6", arg: Some(Expr::Literal("6.d")), .. }`.
That is a `use` of a pseudo-module whose argument holds the version text. The revision itself takes
effect during the parse (`set_current_language_version`); the statement does nothing at run time.
But the spelling was **executable IR** that consumers compared by name. Measured 2026-12-12 on
`main`, they were:

- the compiler's no-op arm (`module == "v6"`);
- `eval_name_scans` (6.e detection by name plus argument text);
- `run_prelude` (`*module != "v6"`);
- `undeclared_routines::conditional` (`!module.starts_with("v6")`);
- `is_known_pragma_name` (accepts `v` + digit);
- `scope_pragma::repeat_of`;
- `prologue_effects::is_inert_pragma`;
- `parser::language_version_of_use`;
- the RakuAST view and lowering of `Statement::LanguageVersion`.

Worse, about 130 `Stmt::Use` patterns match *every* `use`. Through them a language version also
counted as a module load, a pragma, a statement that opens an import scope, and a `use` that imports
routines. Each reader had to know which of those it meant.

## 2. Decision

`Stmt::LanguageVersion { version: String }` holds the version as written after the `v` (`6`,
`6.d`, `6.e.PREVIEW`), the form the RakuAST view renders (`LanguageVersion.new(v6.d)`).

- The parser produces it where it read `use v6...`. Nothing produces `Stmt::Use { module: "v6" }`
  any more, and every name comparison against `"v6"` is gone. That includes `is_known_pragma_name`'s
  `v`-plus-digit rule.
- The compiler compiles it to nothing. `language_version_of_use` and the 6.e detection read it
  directly. The RakuAST view maps it to `RakuAST::Statement::LanguageVersion`, and the lowering
  maps that node back to it.
- **Behaviour is kept.** Each generic `Stmt::Use` site was audited for what `use v6` used to do
  there. Where it mattered, the new variant is listed next to `Use`:
  - it runs no user code (`runs_no_user_code`, the leading-import anchor);
  - it is a compile-time declaration (`scope_scan`, `placeholders`);
  - it keeps its place ahead of hoisted `BEGIN`/`CHECK` (`phasers`);
  - it repeats anywhere (`repeat_of`);
  - a use-only module stays use-only (`run_prelude`);
  - the two checkers that treated it as a routine-importing `use` still give up on such a unit
    (`undeclared_routines/scan.rs`, `undeclared_names.rs`).

  Sites that only filter named modules, or that see nested scopes (a language version is only ever
  a unit's first statement), need nothing. The one intended difference: a unit whose only `use` is
  the language version no longer opens a run-time import scope (`opens_import_scope`), because it
  imports nothing.
- The precompilation cache format is bumped (88): a new `Stmt` variant shifts the discriminants.

## 3. Consequences

- A reader asks `matches!(stmt, Stmt::LanguageVersion { .. })` instead of knowing the
  pseudo-module's name and argument shape. A new generic `Stmt::Use` site no longer treats a
  language version as a module load by accident.
- The two checker bail-outs are now visible as explicit arms. They lose the undeclared-routine and
  undeclared-name checks for every unit that states a language version, even `use v6.d`. Whether to
  narrow them to the revisions that really add routines (`6.e`) is a separate question and is not
  decided here.

## 4. Alternatives rejected

- **A constant for the spelling** (family 2's step 1). It names the string once but keeps the
  ~130 generic `Use` sites treating a version as a load. The variant fixes the cause.
- **Dropping the statement after the parse.** The RakuAST view needs it
  (`Statement::LanguageVersion`), and so do the 6.e scan and `EVAL`'s revision lookup.
