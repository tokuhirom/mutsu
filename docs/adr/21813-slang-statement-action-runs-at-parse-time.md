# ADR-21813: A slang's `statement` action runs as each statement is parsed, and a lexical it merges is declared in the scope being parsed

- **Status**: Accepted (approved by the maintainer, 2026-12-13)
- **Date**: 2026-12-13
- **Issue**: [#21813](https://github.com/tokuhirom/mutsu/issues/21813) (BDD::Behave `t/let/let-bareword`)
- **Related**: [ADR-15762](15762-slangs-by-execution.md) (slangs by execution; Amendment 3
  put the `statement` override in a pre-finalization pass), [ADR-17558](17558-compile-time-use-loads-in-the-program-interpreter.md)
  (compile-time `use` on the program interpreter), #15371 (`merge-generated-lexical-declaration`
  outside `&EXPORT`)

## 1. Context

BDD::Behave's `engage-let-slang` (called from its `sub EXPORT`) mixes a role into the MAIN
actions that overrides the core `statement` action. For each statement rakudo parses, the
override calls the core action, reads the statement's text, and when the statement is
`let(:NAME, ...)`, `let-bang(:NAME, ...)` or `subject(:NAME, ...)`, it installs a lexical routine
`&NAME` in the scope being compiled:

```raku
$*R.current-scope.merge-generated-lexical-declaration(
    RakuAST::VarDeclaration::Implicit::Constant.new(:name('&' ~ $name), :value(anon sub () { ... })),
    :resolver($*R), :force);
```

The statements after it in the same block then parse `NAME` as a call of that routine:

```raku
describe 'basic', {
  let(:owner, { 'ALICE' });
  it 'plain', { expect(owner).to.eq('ALICE') }   # `owner` is the generated &owner
}
```

The name is visible only after the `let` and only in its own block. The suite checks that a
forward reference, an undeclared bareword and a sibling block's name do not compile. It also
checks that a `let` shadowing an existing routine warns: `has-lexical` uses
`$*R.resolve-lexical('&NAME', :current-scope-only)`.

mutsu fails 8 of 12 tests in that file (rakudo 2026.11: 12/12), for two reasons:

1. ADR-15762 Amendment 3 runs a `statement` override in a **pre-finalization pass**
   (`slang_bridge::apply_action_overrides` → `slang_statement_action::apply`), after the whole unit
   has been parsed. By the time the override merges `&owner`, `owner` has already failed the
   parse-time undeclared-routine check ("Undeclared routine: owner").
2. `merge-generated-lexical-declaration` supports only `&EXPORT` (`begin_scope_host`, #15371).

Dawa, the other known `statement` override consumer, only replaces the statement's node. That
works in the pass, but it would work just as well at parse time.

## 2. Decision

### 2.1 The override runs once per statement, when the statement list commits it

When the unit's active slang overrides `statement`, the override is offered each statement that a
statement list commits (`stmt_list` / `stmt_list_with_lines` in `src/parser/stmt/stmtlist.rs`). The
offer happens right after the list accepts the statement and before the list parses the next one,
which is the order rakudo runs the action. Inner statements finish first: a statement inside a
block is offered before the statement that contains the block. A replacement node is lowered and
replaces the committed statement then and there, as the pass does today.

**Which statements.** A statement is offered if it is an element of a statement list: the unit's
top level and every block body, including routine, class, phaser and closure bodies. The other
direct callers of `statement()` parse a statement that is *part of* another one, and that part
is not offered separately. It is seen as part of the enclosing statement, which is offered
whole, as in rakudo, where the `statement` rule wraps the label or prefix:

- `control/labeled_loop.rs` is the statement after `LABEL:`.
- `simple/control_stmts.rs` is the statement form of a phaser (`ENTER say 1`) and of a `LOOP`
  phaser.
- `control/loop_repeat.rs` is the fallback for a typed declaration in a loop header.
- `stmt/mod.rs` (`statement` after a leading `|`) re-enters for the same text.

**Exactly once.** The parser parses speculatively and memoizes statements (`STMT_MEMO`,
`src/parser/stmt/mod.rs`). For example, `{ … }` is tried as a hash and then re-parsed as a block,
and the second parse is a memo hit. So the action is keyed by the statement's source range in
the unit: its start and end offsets, the same range a `MemoKey` covers.

- It runs at most once per range.
- The lexical declarations it merges (§2.3) and its replacement node are recorded under that
  range, in a table kept beside `STMT_ANON_STATES_TLS` and cleared with it.
- When a statement with a range that already ran is committed again, by a memo hit or by the
  re-parse after a discarded attempt, the action does not run again. Its recorded declarations
  are re-applied to the scope that commits it, in the same way the memo replays a statement's
  anonymous-state names.
- A statement committed at the same start offset but with a different end offset is a
  different statement, so the action runs again for it and its record replaces the old one.

The recorded replacement node is re-used in the same way. A statement in a discarded attempt
that never commits runs its action only if a statement list inside that attempt committed it.
Its declarations then sit in a scope that is thrown away, and the surviving parse re-applies
them, so the result is the same as a single run.

The pre-finalization pass stops offering statements to `statement`. It keeps `INFIX-EXPR`,
`PREFIX-EXPR`, `POSTFIX-EXPR`, `numish` and the `statement-control:sym<...>` overrides, which
have no parse-time effect to wait for.

### 2.2 `$*R` answers the parser's scope at that point

While the override runs:

- `$*R.current-scope` is a handle on the innermost parser scope that is open at the statement.
- `$*R.resolve-lexical($name, :current-scope-only)` answers from that scope's declarations (a
  routine `&name`, a sigilless term or a variable), and without the adverb from every enclosing
  scope. A miss is `Nil` (a type object, `nqp::isconcrete` false), as in rakudo.

### 2.3 `merge-generated-lexical-declaration` declares a compile-time lexical in that scope

`merge-generated-lexical-declaration` of a `RakuAST::VarDeclaration::Implicit::Constant` on that
handle declares the name in the parser scope.

- A `&name` becomes a user routine of that scope, so a later `name` parses as its call (and
  `eager` / `lazy` follow the routine-over-prefix rule of #21812).
- Any other name becomes a sigilless term.
- The declaration ends with the scope, so a sibling block does not see it.

The lexical is **bound statically, not by a run-time statement.** In rakudo an `Implicit::Constant`
is a compile-time lexical, so a `BEGIN say owner()` or an `ENTER` phaser of the block already sees
it. mutsu binds it the way it binds a `constant` whose value was computed at parse time: the
scope's static pad entry (ADR-20690) holds the value from the start of the block. The value is an
object the action built at parse time on the program interpreter (ADR-17558), which is the
interpreter that runs the unit, so no copy or replay is needed.

`:force` replaces an existing declaration of the name in that scope. Without it, a second
declaration of the same name in the same scope is an error, as rakudo reports it.

### 2.4 Parsing without running code

The paths that parse without running code never run a `statement` override:

- `parse_program_partial` and `parse_program_recovering` (the LSP and `src/analysis/`).
- `--dump-*`.

These paths already gate off slang activation (docs/security.md). There, a name a slang would
have merged stays undeclared, and a diagnostic may report it. Running user code on those paths
would break the trust boundary that only running a script is trusted.

### 2.5 Precompilation

A unit in which a `statement` override merged a lexical is **not precompiled**: it is parsed
again, with its actions, on every load. Spec files, the consumer, are scripts and are never
precompiled, so this costs them nothing. A module using such a slang pays a re-parse per load
until replaying the merge through ADR-18012 is measured and proposed separately. A unit whose
override only replaces nodes (Dawa) precompiles as before.

### 2.6 Cost

Nothing changes for a unit with no `statement` override. With one, the unit pays one host call
per committed statement (the pass pays this today), one table probe per re-commit, and one
scope insert per merged name.

## 3. Consequences

- BDD::Behave `t/let/let-bareword` can pass. The `statement` override's view of each statement
  is the same as before, so Dawa is unaffected.
- A `statement` override now sees statements in parse order. It used to see them in tree-visit
  order after the whole parse.
- `$*R` gains a parse-time meaning (§2.2) in addition to its BEGIN-time one (`begin_scope_host`).
  The two are answered by different code paths, depending on whether a parse-time action or a
  `BEGIN` phaser is running.

## 4. Alternatives rejected

1. **Keep the pass and defer the undeclared-routine check.** Barewords would have to be
   re-resolved after the pass, and `eager` would still have parsed as the prefix. This adds a
   second resolution phase for one consumer.
2. **Recognize `let(:NAME)` in Rust.** That re-implements one dist's slang. It is the
   recognized-override map that ADR-15762 is retiring.
3. **Run the whole statement list on the host.** That is ADR-15762's long-term end state,
   far beyond the scope here.

## 5. Risks and open questions

- **Statements the RakuAST conversion does not model** are not offered today
  (`slang_statement_action`'s TODO). For BDD::Behave this matters only for `let(...)` calls,
  which are plain call statements that the conversion models.
- **Static binding of a closure value.** If the static pad cannot hold a parse-time closure
  for some scope shape, that shape is recorded in `docs/rakudo-divergences.md` and binds at
  block entry instead. It is not dropped silently.
