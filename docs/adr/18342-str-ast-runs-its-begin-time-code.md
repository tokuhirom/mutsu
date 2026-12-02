# ADR-18342: `Str.AST` runs its source's BEGIN-time code on the calling interpreter, once

- **Status**: Accepted (2026-12-03, the maintainer's decision: D1-D6 as proposed, and the lowered-away-lexical artefact is not copied).
- Date: 2026-12-02
- Related: #18342 (this decision), #18293 and #19127 (its sub-issues), ADR-17558 (compile-time `use` and parse-time `BEGIN` in the program interpreter), ADR-10723 (RakuAST is the frontend IR), [docs/security.md](../security.md) ("Analysis never executes")

## Decision requested

Rakudo's `Str.AST` compiles the string, and that compile runs the source's `BEGIN` phasers. mutsu's `.AST` parse runs none of them. A `BEGIN` in the tree runs only when the tree is `EVAL`'d, and it runs again at every `EVAL`.

**Should a `Str.AST` parse be a compile-time phase of its own on the interpreter that calls `.AST`?** Its `BEGIN`s would run as the parser reaches them. They would see the calling scope, as an `EVAL`'d unit does. The tree would keep what they left, so a later `EVAL` of the tree does not run them again.

## Context

### What rakudo 2026.11 does

| Source given to `.AST` | rakudo | mutsu today |
| --- | --- | --- |
| `BEGIN note "b"; 1` | `b` at `.AST` time | nothing |
| the same tree `EVAL`'d twice | nothing more | `b` at each `EVAL` |
| `{ BEGIN note "n" }; class K { BEGIN note "c" }` | `n`, `c` at `.AST` time | nothing |
| `BEGIN note f()` with the caller's `sub f` | `f` (the caller's routines are visible) | nothing |
| `BEGIN our $Z = 7` | `$GLOBAL::Z` is 7 after `.AST` | unset |
| `my $y; BEGIN { $y = 3 }; say $y`, then `.EVAL` | `3`; DEPARSE still shows the `BEGIN` block | `3` (from running the `BEGIN` at `EVAL` time) |
| `BEGIN die "boom"` | `.AST` throws `X::Comp::BeginTime` | no error |
| `use Test; BEGIN { plan 1 }` | `1..1` at `.AST` time | nothing |
| `CHECK note "c"; INIT note "i"` | `c` at `.AST` time; `INIT` does not run | nothing (#19127) |
| `BEGIN my $name = "C"; class ::($name) { }; C` | the last `C` is a `RakuAST::Type::Simple` | a call `C()` (#18293) |

One more rakudo behaviour is an optimizer artefact rather than a language rule. A caller lexical that the caller's own code never reads is lowered away, so a `BEGIN` in the string reads it as `Rakudo::Internals::LoweredAwayLexical`. For example, `my $x = 5; Q[BEGIN note $x].AST` warns about that type. A lexical the caller does read is visible with its value.

### What mutsu has

ADR-17558 slice 5 runs a unit-level statement-form `BEGIN` at parse time through the compile-time loader (`compile_time_loader::run_begin` → `Interpreter::run_parse_time_begin`). It does so only when all of these hold:

- the parse is the program's own (`compile_time_begin::is_program_parse`);
- the body is *closed*: it reaches only core names, routines imported by the unit's parse-time `use`s, and the unit's plain `my` variables;
- no prologue effect precedes it.

The values it leaves in the unit's variables are replayed into the prologue as plain assignments (§7.17).

`Str.AST` (`runtime/str_ast.rs`) already parses with this interpreter as its loader (`parse_with_loader`), so its `use`s load at parse time. However, its parse kind is "not the program". `run_parse_time_begin` therefore answers `NotTaken` for every `BEGIN`, and the `BEGIN` stays in the tree.

### Trust boundary

`Str.AST` is a method a running program calls, with source it chose to compile. That is the same trust as `EVAL`: the trusted path. The parse-only paths (`--dump-ast`, `--dump-bytecode`, `src/analysis/`, `crates/mutsu-lsp`) never install a loader, and that is what keeps them execution-free (docs/security.md, "Analysis never executes"). Nothing in this decision changes those paths. Any `.AST` source text that one of them encounters is parsed, not run.

## Decision (proposed)

**D1. A `Str.AST` parse is a compile-time phase on the calling interpreter.**
- It gets a third parse kind beside "program" and "other": an *AST unit*.
- The loader runs that unit's `BEGIN`s as the parser reaches them, exactly as it runs the program's.
- `Str.AST($slang)` shares the same kind.
- No new interpreter is built (AGENTS.md "Never build an `Interpreter` to run code").

**D2. The string is its own compunit, whose outer scope is the scope that called `.AST`.** This is the `EVAL` model.
- A `BEGIN` body may read the caller's lexicals and routines, resolved on the running interpreter as an `EVAL`'d unit resolves them.
- The string's own `my` variables belong to the string's unit. As in ADR-17558 §7.17, a `BEGIN` writes to parse-time copies of them.
- Package and `GLOBAL` effects (`our`, a class a `BEGIN` declares, `$*` dynamic writes) are real and stay after `.AST` returns, as on rakudo.
- **Divergence.** mutsu does not copy the lowered-away-lexical artefact: a caller lexical is visible with its value whether or not the caller reads it. Per AGENTS.md this needs the maintainer's decision, recorded in docs/rakudo-divergences.md when it lands (see the open questions).

**D3. A `BEGIN` runs once.**
- A `BEGIN` that ran during `.AST` is marked in the tree as run, together with the values it left in the unit's variables.
- Lowering that tree (`EVAL($ast)`, `$ast.EVAL`) writes those values where the `BEGIN` stood and does not run its body again.
- DEPARSE and the node's RakuAST view still show the source `BEGIN` block. Only the lowering reads the mark.
- This replaces today's run-at-every-`EVAL`, which matches neither rakudo nor the program parse.

**D4. Failures.** A `BEGIN` that dies makes `.AST` throw `X::Comp::BeginTime`, with the string's unit name as its file, the same as an `EVAL` compile error.

**D5. BEGIN-time values feed the parse that follows.** Once a `BEGIN` has run, a later construct that rakudo resolves at compile time reads its result. The first such construct is an indirect declarator name, `class ::($name)` (#18293). Today `parse_indirect_decl_name` keeps `__INDIRECT_DECL_NAME__` for a non-literal name; it would instead evaluate the name when every variable it reads holds a BEGIN-time value. The same mechanism serves the program parse.

**D6. CHECK.** The end of an AST unit's parse runs its `CHECK` phasers in reverse order, with the same once-only marking as D3 (#19127). `INIT`, `ENTER` and the run-time phasers stay with the lowered unit, as on rakudo.

### Which BEGINs run at `.AST` time

The program parse's candidate rule exists because the program's prologue runs effects that a parse-time `BEGIN` must not overtake. An AST unit has no prologue of its own: the string is compiled and handed back, never run. Under D2 the "closed" test therefore widens to admit the caller's scope.

The order of slices:

1. A top-level statement-form `BEGIN` (D1-D4).
2. `CHECK` (D6).
3. Indirect declarator names (D5).
4. A `BEGIN` nested in a block or a package body. Such a `BEGIN` stays in the tree and runs at `EVAL` time until this slice lands; that remainder is recorded in docs/rakudo-divergences.md.

## Consequences

- `.AST` can now have side effects: output, `GLOBAL` writes, module loads. That is rakudo's contract, and the reason `.AST` is a trusted-path method.
- A test or tool that called `.AST` only to inspect a tree, and relied on its `BEGIN`s not running, sees them run. That is the documented rakudo behaviour.
- The tree's "ran" mark is new state on a `RakuAST::StatementPrefix::Phaser::Begin` node. It carries values, so a tree built by hand through the RakuAST API and never parsed has no mark, and its `BEGIN` runs when lowered, as on rakudo.
- #18293 and #19127 become slices of this ADR rather than separate designs.

## Alternatives considered

- **Keep running a `BEGIN` at `EVAL` time only.** This is today's behaviour. It cannot fix #18293: the parse that classifies `C` happens before any `EVAL`. It also runs the `BEGIN` once per `EVAL`.
- **Run the `.AST` parse in a fresh interpreter.** This would isolate the effects, but rakudo does not isolate them (`our` and `GLOBAL` writes persist), and AGENTS.md bans building an `Interpreter` to run code.
- **Reuse the program parse kind for `.AST`.** That would apply the prologue-ordering rule, and the caller-blind "closed" test, to a unit that has no prologue. Most `BEGIN`s that read a caller routine would stay `NotTaken`.

## Decided questions

The maintainer decided both open questions on 2026-12-03:

1. The scope is D1-D6 as proposed.
2. D2's divergence stands. A caller lexical stays visible with its value, even where rakudo's optimizer lowers it away. The entry in docs/rakudo-divergences.md lands with the slice that implements D2.
