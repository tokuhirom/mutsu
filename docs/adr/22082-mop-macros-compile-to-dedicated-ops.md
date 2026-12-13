# ADR-22082: MOP macros compile to dedicated ops, not method calls

- **Status**: Accepted
- **Relates to**: ADR-21132 (amends D6: the MOP macros are neither cascade arms nor protocol
  steps, and this ADR removes them from dispatch), ADR-11276 (built-in methods are handler rows),
  ADR-0019 (`classify_call_receiver`, the receiver step)

## 1. Context

In Rakudo, `.WHAT`, `.HOW`, `.WHO`, `.WHERE`, `.VAR`, `.REPR` and `.DEFINITE` written as a plain
identifier method call are not method calls. `RakuAST::Call::Method.IMPL-SPECIAL-OP`
(`src/Raku/ast/call.rakumod`) maps each name to a primitive op: `what`, `how`, `who`, `where`,
`p6var`, `p6reprname` and `p6definite`. `IMPL-POSTFIX-QAST` emits that op instead of a method
dispatch, and `PERFORM-CHECK` refuses the macro forms that make no sense:

- `5.WHAT(1)`: `X::Syntax::Argument::MOPMacro` at compile time.
- `5.?WHAT`, `5.+WHAT`, `5.*WHAT`: a compile-time error ("Cannot use .? on a non-identifier
  method call").

A special op is a primitive on the value itself, so it neither autothreads nor consults the
receiver's methods. `any(1, 2).WHAT` is `(Junction)`, and with `class C { method WHAT { 'mine' } }`,
`C.new.WHAT` is `(C)`.

`Mu` also declares real methods of all seven names (`Mu.^can('WHAT')` is true). Every call that is
not the plain identifier form reaches them, or a user override, through ordinary dispatch: a quoted
call `C.new."WHAT"()` (gives `mine`), a dynamic name `5."$n"()`, a hyper call `@a».WHAT`,
`.^find_method('WHAT')` and `callsame`.

`.WHY` is not one of them. It is an ordinary `Mu` method, and mutsu already has it as a row
(`mu_identity.rs`).

mutsu compiles all of these as ordinary `CallMethod` / `CallMethodMut` calls, then tells the
macros apart at run time by name:

- `methods_dispatch_match.rs` answers `VAR`/`WHAT`/`HOW`/`WHO`/`WHY` in a `match method`. These
  are the five arms `method-rows-report.py --arms --list` still reports for ADR-21132 D6
  condition 1.
- `vm_receiver_classify::is_pseudo_method` and the `skip_pseudo_method_native` flag make a quoted
  call skip the native answer only when the class declares a method of that name. The flag leaked
  into nested dispatch once (`any("5","6").raku` rendered `any(5, "6")`), and that bug is
  documented at its setter.
- `receiver_step.rs`, `hyper_seq.rs` and the receiver classifier each list some of the names.

So mutsu differs from Rakudo in the following ways (main @ `2a660f8d`):

| code | rakudo | mutsu |
| --- | --- | --- |
| `Mu.^can('WHAT')`, `'HOW'`, `'VAR'` | true | false (no `Mu` row) |
| `5.WHAT(1)` | `X::Syntax::Argument::MOPMacro`, compile time | `X::Method::NotFound`, run time |
| `5.?WHAT` | compile-time error | `Nil` |

ADR-21132 D6 condition 1 closes #11276 only when no arm names a built-in method. Declaring the
five arms an exception would leave the run-time name test in place. The maintainer rejected that:
the names are a compile-time matter in Rakudo, and they should be one in mutsu too (project thread,
2026-12-14 JST).

## 2. Decision (proposed)

### D1. The compiler emits a dedicated op for the plain identifier form

A method call `EXPR.NAME` compiles to a new opcode `MopMacro(kind)` when all of the following
hold:

- `NAME` is one of `WHAT`, `HOW`, `WHO`, `WHERE`, `VAR`, `REPR`, `DEFINITE`;
- the name is an identifier (not quoted, not `."$name"()`);
- the call has no dispatcher modifier (not `.?`, `.+`, `.*`, `.^`, and not hyper);
- it has no arguments.

`kind` is a closed enum (`MopMacroKind::{What, How, Who, Where, Var, Repr, Definite}`), so the
op's handler tests no name. The operand is evaluated like any method-call invocant. The op
answers from the value directly, through the same functions the run-time arms call today
(`dispatch_what`, `dispatch_how`, `dispatch_who`, and so on). It does not autothread a Junction
and it does not consult the receiver's methods.

The call form `WHAT(x)` (`mop_macro_call.rs`, #20164) compiles to the same op when the name is not
taken by a declaration of the program, which is the rule it already uses.

### D2. `.VAR` compiles to a container load

`p6var` returns the operand's container. For a variable operand (`$x.VAR`, `@a.VAR`, an attribute,
an element `@a[0].VAR`) the compiler emits the load of the container, the same container
`CallMethodMut` reaches today through the target name or slot. For any other expression it emits
the value: a non-container's `.VAR` is itself, as in Rakudo. This is the one kind whose operand
differs from a method invocant. It is decided at compile time from the operand's syntax, as Rakudo
does.

### D3. The refused forms are compile-time errors

- Arguments: `X::Syntax::Argument::MOPMacro` with `macro => NAME`, raised by the compiler.
- `.?NAME`, `.+NAME`, `.*NAME`: the compile-time error Rakudo raises.

Neither form reaches run time.

### D4. Every other form is ordinary dispatch, so `Mu` gets the missing rows

`Mu.WHAT`, `Mu.HOW`, `Mu.VAR` and `Mu.REPR` become rows, next to the existing `DEFINITE`, `WHERE`
and `WHO` rows (and the `WHY` row, which is not a macro). A quoted, dynamic or hyper call, and
`.^find_method` / `.^can` / `callsame`, then find a user method first and `Mu`'s row otherwise, by
the ordinary MRO walk. Nothing in dispatch special-cases the names.

### D5. What goes

- The five arms in `methods_dispatch_match.rs`.
- `skip_pseudo_method_native`, `is_pseudo_method` and `note_quoted_pseudo_skip`. A quoted call is
  now plain dispatch, where a user method wins by the MRO.
- The macro names in the receiver step's lists (`receiver_step.rs`, the receiver classifier,
  `hyper_seq.rs`), where they exist only because a macro reached dispatch. A name stays only if a
  `Mu` row needs it for an ordinary dispatched call.

### D6. ADR-21132 D6 condition 1 is unchanged

The close condition stays "no arm naming a built-in method". The MOP macros satisfy it by leaving
dispatch, not by being exempted.

## 3. Options considered

- **A. Compile to a dedicated op (D1–D5, recommended).** This is what Rakudo does. The run-time
  name tests and the leaky flag go, the three gaps in the table close, and the macros skip method
  dispatch entirely, which makes them faster.
  - Con: `.VAR`'s operand is decided at compile time (D2). Each operand shape (variable, attribute,
    element, expression) needs its own test.
- **B. Declare them an exception in ADR-21132 D6.** The arms stay as a named protocol step.
  - Pro: no work.
  - Con: the run-time name test, the flag and the three gaps stay, and a quoted call keeps its own
    special path. The maintainer rejected this option (§1).
- **C. Make them rows only.** Drop the macro behaviour and dispatch `.WHAT` like any method.
  - Con: `C.new.WHAT` would call a user `method WHAT`, which differs from Rakudo. A Junction
    would autothread `.WHAT`. Rejected.

## 4. Implementation plan

One PR, under the campaign's rules ("Part of #11276"):

1. `MopMacroKind` and the `MopMacro` opcode, plus the compiler rule (D1, D2), including the call
   form.
2. The compile-time errors (D3).
3. The `Mu.WHAT`/`HOW`/`VAR`/`REPR` rows (D4).
4. The deletions (D5). After this step, `method-rows-report.py --arms --list` reports 0.

Tests, each checked against rakudo:

- `C.new.WHAT` with a user `method WHAT` gives `(C)`, while `C.new."WHAT"()` and
  `C.new."$n"()` call the user method.
- `any(1, 2).WHAT` gives `(Junction)`; `(1, 2)».WHAT` gives `((Int) (Int))`.
- `.VAR` of a scalar, an array, an attribute, an element and a non-container expression.
- `5.WHAT(1)` gives `X::Syntax::Argument::MOPMacro`; `5.?WHAT` is a compile-time error.
- `Mu.^can($_)` is true for all seven names; `.^find_method('WHAT')(5)` gives `(Int)`.
- A Proxy operand: `.WHAT` describes the FETCHed value, and `.VAR` gives the Proxy.

## 5. Consequences

- The MOP macros cost one op, with no method lookup.
- A quoted pseudo-method call is ordinary dispatch, so the flag that once leaked into nested
  dispatch is gone.
- ADR-21132 D6 condition 1 can reach 0 without an exception.
- `.VAR` depends on the operand's syntax at compile time, as it does in Rakudo.
