# ADR-21813: A slang's `statement` action runs as each statement is parsed, and a lexical it merges is declared in the scope being parsed

- **Status**: Proposed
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

### 2.1 The override runs when the statement has been parsed

When the unit's active slang overrides `statement`, the statement-list parser offers each
statement to the override as soon as that statement has been parsed (its node and its span),
before it parses the next statement. This is the order in which rakudo runs the action. The
statement-list loop is the one funnel every statement passes through, so there is a single
call site. Inner statements finish first, as in rakudo: a statement inside a block is offered
before the statement that contains the block. A replacement node is lowered and replaces the
parsed statement then and there, as the pass does today.

The pre-finalization pass stops offering statements to `statement`. It keeps `INFIX-EXPR`,
`PREFIX-EXPR`, `POSTFIX-EXPR`, `numish` and the `statement-control:sym<...>` overrides, which
have no parse-time effect to wait for.

### 2.2 `$*R` answers the parser's scope at that point

While the override runs:

- `$*R.current-scope` is a handle on the innermost parser scope that is open at the statement.
- `$*R.resolve-lexical($name, :current-scope-only)` answers from that scope's declarations (a
  routine `&name`, a sigilless term or a variable), and without the adverb from every enclosing
  scope. A miss is `Nil` (a type object, `nqp::isconcrete` false), as in rakudo.

### 2.3 `merge-generated-lexical-declaration` declares the name in that scope

`merge-generated-lexical-declaration` of a `RakuAST::VarDeclaration::Implicit::Constant` on
that handle does two things:

- **Parse time:** it declares the name in the parser scope. A `&name` becomes a user routine
  of that scope, so a later `name` parses as its call (and `eager` / `lazy` follow the
  routine-over-prefix rule of #21812). Any other name becomes a sigilless term. The
  declaration ends with the scope, so a sibling block does not see it.
- **Run time:** it appends a generated statement right after the statement being acted on.
  That statement binds the lexical in the same block to the declaration's value. The value is
  an object the action built at parse time on the program interpreter (ADR-17558), which is the
  interpreter that runs the unit, so the generated statement carries it as a compile-time
  constant, as a `BEGIN`-time constant is carried.

`:force` replaces an existing declaration of the name in that scope. Without it, a second
declaration of the same name in the same scope is an error, as rakudo reports it.

### 2.4 Cost

Nothing changes for a unit with no `statement` override. With one, the unit pays one host call
per statement, which the pass pays today, plus one scope-table insert per merged name.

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

- **Precompilation.** A precompiled unit would have to store the generated closure. Spec files
  are scripts and are not precompiled, which covers the consumer. A module that uses such a
  slang falls back to not precompiling the generated binding (it re-runs the action at load
  through the ADR-18012 replay) until that path is measured.
- **Statements the RakuAST conversion does not model** are not offered today
  (`slang_statement_action`'s TODO). For BDD::Behave this matters only for `let(...)` calls,
  which are plain call statements that the conversion models.
