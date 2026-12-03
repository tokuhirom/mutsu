# ADR-18342: `Str.AST` runs its source's BEGIN-time code on the calling interpreter, once

- **Status**: Accepted (2026-12-03, the maintainer's decision: D1-D6 as proposed, and the lowered-away-lexical artefact is not copied).
  Amendment 1 (nested `BEGIN` reaching variables) is Accepted (2026-12-03, the maintainer's decision: option A, and the table also feeds the program parse).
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

## Amendment 1 (Accepted, 2026-12-03): a nested `BEGIN` that reaches variables

Slice 4 (#20134) runs a nested `BEGIN` at `.AST` time only when its body reaches no variable at all. A nested `BEGIN` that reads or writes a variable still waits for `EVAL`. That remainder is divergence C17 in docs/rakudo-divergences.md. Closing it needs two decisions that D1-D6 do not cover.

### What rakudo does

A variable that a nested `BEGIN` reaches holds its BEGIN-time value, which is usually none. What the `BEGIN` writes becomes the variable's **static** value. Every entry of the variable's scope starts from that value, from the scope's first statement on, not only from the `BEGIN`'s position. This is ADR-0134 §2.1's contract:

```raku
sub f($p) { BEGIN say "p=", $p.raku }            # p=Any, during the parse
{ my $v; say "before=", $v; BEGIN $v = 5 }      # before=5
sub g { my $w; BEGIN $w = 6; $w++; $w }; say g(), g();   # 77
Q[{ my $v; say $v; BEGIN $v = 5 }].AST.EVAL;    # 5
```

mutsu gives the same results for the program and for `EVAL`. ADR-0134 lifts such a `BEGIN` into the unit's prologue and gives each variable it reaches a static cell. At `.AST` time there is no prologue and no frame, so slice 4 leaves the `BEGIN` in the tree.

### The two gaps

1. **Which variable a name means.** At the `BEGIN`'s position the parser must tell a variable of an enclosing scope from a caller variable of the same name. Enclosing-scope variables include a block's `my`s, a routine's or pointy block's parameters, and a `my` inside an expression (`if my $x = ...`). The parser's scopes (`LexicalScope`) record routines, types and terms, but not variables. Slice 4 records only the variables of finished top-level statements (`UNIT_DECLARED_VARS`).
2. **Where a written value goes.** D3 writes what a `BEGIN` left as an assignment where the `BEGIN` stood. That is right for a top-level `BEGIN` over a unit variable, where the unit's prologue replays it in order (ADR-17558 §7.17). It is wrong for an enclosing-scope variable, which must start from the value on every entry of its scope. `before=5` and `77` above both depend on that.

### Options

- **A (recommended). Parse-time variable table and static values carried on the tree.**
  - Each `LexicalScope` records the variables its declarations introduce. That covers a `my` declarator when it is parsed, at any depth, and a signature's parameters when the body's scope is pushed (`sub_decl`, `method_decl`, the pointy-block and `for` paths).
  - A nested `BEGIN` may then reach a variable of an enclosing scope. It runs over a parse-time copy of that variable, starting from an earlier `BEGIN`'s value or else from the undefined value of its type (`Any` for `$`, an empty array or hash). A caller variable stays reachable only when no enclosing scope declares the name.
  - The `BeginRan` mark keeps the values keyed by the declaring scope as well as the name. Lowering gives that `VarDecl` the ADR-0134 static half (`VarMarks::begin_static`) initialized from the value, as the prologue's static cells do. The `BEGIN`'s own replay at its position then writes nothing for such a variable.
  - Parameters keep their BEGIN-time `Any` and are not writable at BEGIN time, as on rakudo.
- **B. Post-parse lifting.** At the end of the `.AST` parse, run the remaining nested `BEGIN`s through ADR-0134's lifting over the finished tree, with static cells, in source order among themselves. It reuses the existing machinery. However, those `BEGIN`s then run after every later top-level `BEGIN` of the string, so output order and a later `BEGIN` that reads their effect diverge from rakudo.
- **C. Keep C17.** The `BEGIN` runs once and sees the right variable, only at `EVAL` time.

### Questions for the maintainer

1. Adopt option A? It changes the parser's scope bookkeeping (a variable table per scope) and how a ran `BEGIN`'s values lower (into the declaration's static half rather than an assignment at the `BEGIN`).
2. Should the same variable table also feed the program parse? Under ADR-17558 §7.1, nested program `BEGIN`s keep their prologue position, so it would change nothing there now. It would be the groundwork for running them at parse time later.

### Decision

The maintainer decided both questions on 2026-12-03 (recorded on #20138 and #18342):

1. Option A: a parse-time variable table per scope, with a value a nested `BEGIN` writes carried on the tree into the declaration's ADR-0134 static half.
2. Yes: the same variable table also feeds the program parse, not only `Str.AST`.
