# ADR-22082: MOP macros compile to dedicated ops, not method calls

- **Status**: Accepted
- **Supersedes**: ADR-15829 (the guarded pseudo-method lane, `vm_pseudo_method_lane.rs`)
- **Relates to**: ADR-21132 (amends D6: the MOP macros are neither cascade arms nor protocol
  steps, and this ADR removes them from dispatch), ADR-11276 (built-in methods are handler rows),
  ADR-0019 (`classify_call_receiver`, the receiver step), ADR-0064 and ADR-0057 (the `.VAR`
  descriptor and cell rules)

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

ADR-15829 already decided to compile the unquoted, argument-less calls to a dedicated opcode. It
was built as a guarded lane at the top of `CallMethod` / `CallMethodMut`
(`vm_pseudo_method_lane.rs`): the lane answers a few receiver kinds and sends every other receiver
down the generic path, where the run-time name tests answer it. This ADR replaces that lane with an
op that answers every receiver, so the generic path no longer needs the names.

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

### D2. `.VAR` decides at run time whether its operand is a container

Rakudo's `p6var` is a run-time op. It takes its operand without decontainerizing it and returns the
container if the operand is one, and the value itself otherwise. The syntax does not decide it:

| code | rakudo |
| --- | --- |
| `g().VAR` (`sub g is rw { $x }`) | `Scalar` |
| `f().VAR` (`sub f { my $y = 1; $y }`) | `Int` |
| `@a.head.VAR` | `Scalar` |
| `self.a.VAR` (an `is rw` accessor) | `Scalar` |
| `(my $z = 1).VAR`, `%h<a>.VAR` | `Scalar` |

So the operand of `MopMacro(Var)` is evaluated the way a method-call invocant is, keeping its
container. The op returns the operand if it is a container (a `Scalar`, a `Proxy`, an element's
container) and the value otherwise. The only thing the syntax decides is which load puts a variable
operand on the stack: for `$x.VAR`, `@a.VAR`, an attribute or an element `@a[0].VAR`, the compiler
emits the load of the variable's container, as the target name or slot of `CallMethodMut` does
today.

The descriptor rules carry over unchanged. The container the op returns is the one that load
produces today, with its descriptor (ADR-0064's `var_meta_descriptor_defers` /
`try_var_meta_delegate`) and its boxed cell (ADR-0057), so `my Int $t; $t.VAR.of` stays `(Int)` and
a captured scalar's `.VAR` keeps its declaration-site identity. `@a.AT-POS(0).VAR` and
`(True ?? $x !! 0).VAR` give `Int` in mutsu today where rakudo gives `Scalar`; fixing them is
welcome but not required.

### D3. The refused forms are compile-time errors

- Arguments: `X::Syntax::Argument::MOPMacro` with `macro => NAME`, raised by the compiler.
- `.?NAME`, `.+NAME`, `.*NAME`: the compile-time error Rakudo raises.

Neither form reaches run time.

### D4. Every other form is ordinary dispatch, so `Mu` gets the missing rows

`Mu.WHAT`, `Mu.HOW` and `Mu.VAR` become rows, next to the existing `DEFINITE`, `WHERE`, `WHO` and
`REPR` rows (and the `WHY` row, which is not a macro). A quoted, dynamic, qualified or hyper call,
and `.^find_method` / `.^can` / `callsame`, then find a user method first and `Mu`'s row otherwise,
by the ordinary MRO walk:

- `C.new."WHAT"()`, `C.new."$n"()` and `(C.new,)».WHAT` call a user `method WHAT`.
- `C.new.C::WHAT` calls the user method, and `C.new.Mu::WHAT` calls `Mu`'s row and gives `(C)`
  (mutsu gives `(Mu)` today).

ADR-15829's alternatives rejected making `WHAT`/`HOW`/`VAR` rows as the way to speed up the plain
call. These rows serve a different purpose: they are what the forms other than the plain call
dispatch to. The plain call never reaches them.

### D5. What goes

- The five arms in `methods_dispatch_match.rs`. The `WHY` arm goes for a different reason from
  the other four: `.WHY` is not a macro and does not become the op, but `Mu.WHY` is already a row,
  so ordinary dispatch reaches it.
- `vm_pseudo_method_lane.rs` (ADR-15829's lane), which the op replaces.
- `skip_pseudo_method_native`, `is_pseudo_method` and `note_quoted_pseudo_skip`. A quoted call is
  now plain dispatch, where a user method wins by the MRO.
- The macro names in the receiver step's lists (`receiver_step.rs`, the receiver classifier,
  `hyper_seq.rs`), where they exist only because a macro reached dispatch. A name stays only if a
  `Mu` row needs it for an ordinary dispatched call.

The other name tests on main, and whether each goes or stays:

| site | goes or stays | why |
| --- | --- | --- |
| `builtin_shadow.rs` `is_mop_pseudo_method` | goes | a user method shadows the row by the MRO, quoted or not |
| `methods_mut_dispatch.rs` (the pseudo-method list near the native skip) | goes | it exists for the quoted-call skip |
| `methods_call_dispatch.rs` (the custom-HOW exclusion list) | macro names go | the plain call no longer reaches it; a quoted call asks the custom HOW like any method |
| `find_method_intercept.rs` | goes | `.^find_method('WHAT')` finds the `Mu` row |
| `vm_call_method_compiled_interpret.rs`, `vm_call_method_plain_lane.rs`, `vm_call_method_compiled_mut.rs`, `vm_hyper_method_ops.rs` (the "never a user method" name lists) | macro names go | only the plain call skipped the user method, and it is now the op |
| `methods_mut_dispatch.rs` and `methods_call_dispatch.rs` (`VarRef` and by-name `.VAR`), `vm_call_site_ops.rs`, `vm_named_method_binding.rs` | stay for now | they are the variable-operand container load of D2, reached by the target name; they go when that load compiles to its own op |
| `methods_call_dispatch.rs` (the `NQPMu` allow-list) | stays | it is the method set of one receiver type, not a macro test |
| `boot_collection.rs`, `cstruct_layout.rs`, `native_methods/concurrency.rs`, `slang_activation.rs` | stay | these are how one receiver kind answers the question; the op asks them for that receiver |
| `whatever.rs`, `whatever_curry` | stay | `*.WHAT` is not curried (rakudo's `IMPL-PRIMES` gives the macros no prime), a parse-time decision |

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
- `.VAR` of a container-returning call: `g().VAR` (`is rw` sub), `self.a.VAR` (`is rw` accessor)
  and `@a.head.VAR` give `Scalar`; `f().VAR` (a plain sub) gives `Int`; `my Int $t; $t.VAR.of`
  gives `(Int)`.
- `C.new.Mu::WHAT` gives `(C)`, and `C.new.C::WHAT` calls the user method.
- `*.WHAT` gives `(Whatever)`, not a `WhateverCode`.

## 5. Consequences

- The MOP macros cost one op, with no method lookup.
- A quoted pseudo-method call is ordinary dispatch, so the flag that once leaked into nested
  dispatch is gone.
- ADR-21132 D6 condition 1 can reach 0 without an exception.
- `.VAR` depends on the operand's syntax at compile time, as it does in Rakudo.

## 6. Implementation status

- 2026-12-16: the op answers `WHAT`, `HOW`, `WHO`, `WHERE`, `REPR` and `DEFINITE`; the parser
  refuses arguments and `.?`/`.+`/`.*` for all seven names (D3); `Mu` has late rows for `WHAT`,
  `HOW`, `WHO`, `WHY` and `VAR` and deferral-base rows for `WHAT`, `HOW` and `WHO` (D4); the D5
  name tests for those six names are gone or narrowed to `.VAR`.
- 2026-12-16: `.VAR` of an operand that is not a variable (a call, an element, an item, a
  `Proxy`) is the op too (D2); `.VAR` of a variable keeps the variable's descriptor path, which
  is not a name test of the dispatch. The last by-name arm, the `skip_pseudo_method_native`
  flag, `is_pseudo_method`, `quoting_matters` and `vm_pseudo_method_lane.rs` are gone (D5);
  `method-rows-report.py --arms` reports 0.
