# ADR-19903: A slang declarator's meta-object is minted at parse time and adopted by the unit

- **Status**: Accepted (2026-12-02, maintainer approval); routing suspended by the 2026-12-02
  amendment (#19948, maintainer decision) and restored by ADR-19959 §7 (2026-12-03)
- **Date**: 2026-12-02
- **Issue**: [#19903](https://github.com/tokuhirom/mutsu/issues/19903), sub-issue of
  [#17558](https://github.com/tokuhirom/mutsu/issues/17558)
- **Related**: ADR-17558 (§2.8, §7.18), ADR-17243 (action replay), ADR-13370 (class replay),
  ADR-15762 (slangs by execution), ADR-17741 (package declarator resolver)

## 1. Context

ADR-17558 loads a `use`d module in the program's interpreter when the parser reaches the `use`.
Its §7.18 lets that interpreter host the productions of a slang it loaded: hooks, action
overrides and `statementlist` wrappers run on the parse's own thread, and nothing is replayed.

One kind of slang is left on the **activation interpreter**, the second interpreter on its own
thread that hosted every slang before §7.18. That is a slang that overrides a declarator
(`routine-declarator`, `scope-declarator`, `package-declarator`). Its action works on the object
the production declares:

```raku
method routine-declarator:sym<tagged>(Mu $/) {
    my $method = $<method-def>.ast;
    $method.meta-object does Tagged;        # t/lib/MetaObjectIdentitySlang
    self.DECLARATOR($/, $method);
}
```

Other cases are EEL's `pattern` and a `FOREIGN-LANG` package declarator.

In rakudo the declared `Method` exists when the action runs. RakuAST builds it at BEGIN time,
and the class that holds it is composed at its closing brace.

In mutsu, neither exists until the unit runs:

- a class is registered by its `RegisterDecl` in the prologue (`exec_register_class_op`), by
  name, in the world registry;
- its methods are installed from compiled code at that point;
- `meta-object` on a method node is answered by asking the class for the method
  (`rakuast_node::method_value`), which only works once the class is registered.

So today:

1. The action runs in the activation interpreter at parse time, against objects that interpreter
   makes up.
2. The node it attached reaches the unit, together with a record of the slang's own action calls.
3. When the unit reaches the statement, `__mutsu_slang_replay_actions` calls the actions again,
   now against the real class and method (`slang_replay_owner`). A production that minted a class
   replays its metamodel calls instead (ADR-13370 §3a).

The costs of that split:

- **Two interpreters.** The activation interpreter, its thread and the channel protocol
  (`slang_link::SlangHost::Thread`) exist only for these slangs and for the slangs the loader
  does not take (§7.10).
- **Actions run twice**, once per interpreter. ADR-13370 and ADR-17243 require every action to
  be repeatable.
- **Effects land at the statement's position, not at BEGIN time.** Code before the production
  that reads what an action registered sees it unregistered (ADR-17243 §4).
- **The replay must name every role** the host composed. A slang registered through a `my` or
  anonymous role keeps its effects in the host (#17008).

Moving these slangs in process without changing who builds the object does not work. The
parse-time action would act on a stand-in, and the replay would then run the same effects a
second time, in the same interpreter (a registry push twice, a counter bumped twice).

## 2. Decision

**The object a hosted declarator production declares is minted at parse time, in the program's
interpreter. The node keeps it, and the unit adopts that same object when it registers the
declaration.**

### 2.1 Minting

When a hosted production's action first asks a declaration node for its `meta-object`, the
loader (`CompileTimeLoader`) mints the object. A package declarator's package is minted when
the action asks the package node, or when the resolver hands the action the package
(ADR-17741 §2.3).

- **A package** (`class`, `role`, a slang's own `FOREIGN-LANG` kind): its type object, made by
  the package's HOW (`new_type`). It is registered in the world registry under its name with a
  *pending* mark, so the unit's `RegisterDecl` for the same declaration site finds it.
- **A routine** (`method`, `submethod`, `sub`): a code object with a **deferred body**, a routine
  whose signature and name are known (they are on the node) but whose code is filled in when
  the unit compiles. Calling it before then dies with an error naming the routine and saying its
  body is not compiled yet.

The node's existing `meta-object` memo (#17415) becomes the identity slot. Every later ask
returns the minted object, including the one the unit's compile asks.

### 2.2 Adoption

- **Class registration** (`exec_register_class_op`): a declaration site with a minted, pending
  type object adopts it instead of making a new one. It composes into it and clears the pending
  mark. Roles mixed into the type object at parse time stay.
- **Routine installation:** a declaration with a minted routine fills the routine's deferred body
  with the compiled code, then installs that object. A mixin applied at parse time
  (`does Tagged`) and attributes written through it stay, because it is the same object.
- **A multi candidate** is adopted as the candidate the node declares, as `multi_candidate`
  already matches it today.

### 2.3 What goes

Once every declarator production is hosted in process:

- `slang_action_replay`, `slang_class_replay` and `slang_declarator_replay`;
- the `__mutsu_slang_replay_actions` statement the host returns;
- `REPLAY_OWNER`;
- the activation interpreter's declarator path.

The activation interpreter itself remains only for the slangs the loader does not take (§7.10).
Removing those is not part of this decision.

### 2.4 Analysis never executes

Unchanged from ADR-17558 §2.5 and `docs/security.md`. Minting runs only while the program is
being compiled by the trusted interpreter that will run it. A parse-only path (`--dump-*`,
`crates/mutsu-lsp`, `src/analysis/`) hosts no slang and stays gated off from the minting step,
and a test pins that.

### 2.5 Conditions of the approval (2026-12-02)

- **Precompilation.** A module whose own compile runs a declarator slang keeps the current path
  (activation interpreter and replay) until the precomp question in §5 is settled.
- **No dual path.** The three replay mechanisms (§2.3) are retired in the same campaign that
  moves declarator slangs in process. The precomp exception above is the only path that keeps
  them, and only until §5's precomp question is decided.

## 3. Consequences

- A declarator slang's actions run once, at parse time, in the interpreter that runs the unit, as
  on rakudo. A `BEGIN` after the production sees their effects.
- The repeatable-action requirement and #17008's named-role requirement go away for these slangs.
- Registration gains a "take the object that already exists" path for a declaration site. That
  is the same shape the parse-time `multi` stamping uses (§7.13: identity decided at parse time,
  honoured by the prologue).
- A routine can exist before its body. This is new, and its failure mode is a call before the
  unit compiles: a `BEGIN` that calls a method a slang declared earlier in the same unit. That
  dies with a clear error until that `BEGIN` shape is itself moved (ADR-17558 5b).

## 4. Alternatives

1. **Keep the split (status quo).** The activation interpreter and the three replay paths stay
   for as long as declarator slangs exist. ADR-15762 and ADR-17558 §2.8 both name the
   in-process host as the end state, so this leaves the campaign unfinished by design.
2. **Host in process, but keep replaying.** Every effect runs twice in one interpreter. This
   breaks exactly the slangs the replay exists for (Qwiratry's registry).
3. **Compile the declared routine's body at parse time**, the full BEGIN-time compile model. The
   body's compile needs its enclosing scope's slot layout and captures, which mutsu decides when
   the unit compiles. This is much larger, and §2.1's deferred body gives the action everything it
   reads (name, signature, identity, mixins) without it.

## 5. Open questions

- **Precompilation.** A module whose own compile ran a declarator slang:
  - Does its precompiled form carry the minted objects' parse-time state (mixins, attributes the
    action set)?
  - Or does loading it re-run the action?

  Rakudo serializes the objects. mutsu's precomp (ADR-12026) stores code, not object graphs.
  Until that is decided, such a module may keep the current path, marked with a `// TODO:`.
- **A custom HOW's `new_type`** for a `FOREIGN-LANG` package: does it run at parse time with
  everything it needs, given that the package's body has not been compiled?
- **Errors.** A parse that fails after a type object was minted leaves a pending registration.
  The loader must drop it, as it drops a failed load's registrations today.

## Amendment (2026-12-02, #19948): the in-process route waits for parse-time composition

Running declarator actions in process at parse time broke Qwiratry (11 test files) and
Grammar::BNF's slang test. The cause is ordering, not the minting. Rakudo composes a package when
its body closes, at parse time, so a package's HOW `compose` runs right after the actions of the
productions in its body and before the next package's actions. Qwiratry's `transformer` HOW takes
the molds its `mold` actions registered at that point and clears the registry. mutsu composes a
package only when the unit runs, after the whole parse. With every action at parse time, the first
transformer collected every mold of the file, and the later ones collected none. The run-time
replay (ADR-17243) put each action just before its package's compose, which is rakudo's relative
order.

So declarator slangs go back to the activation interpreter and its replay
(`declares_through_host` in `src/runtime/compile_time_slang.rs`), for the program's parse and a
module's compile alike. The minting and adoption of §2.1-§2.2 stay in place but are not reached.
They become the route again once a package composes at parse time when its body closes
(ADR-19959, [#19959](https://github.com/tokuhirom/mutsu/issues/19959)), which is now a
prerequisite of §2.3. `t/lang/parsing/slang-declarator-action-before-compose.t` pins the order.
The assertions that only the in-process route satisfies are removed with it. That slice of
ADR-19959 adds them back (maintainer decision, 2026-12-02):
- the two of `slang-declarator-action-at-parse-time.t` that pinned parse-time timing (a parse-time
  `BEGIN` sees the actions' effects);
- in `slang-declarator-proto-at-parse-time.t` (#19949), the same timing assertion and the four
  that the installed methods are the objects the action mixed a role into.

**Routing restored (2026-12-03, ADR-19959 §7).** Packages now compose when the parser closes them
(ADR-19959 slice 2), and code an action compiles at parse time sees its position's scope
(ADR-19959 §7.2), so declarator slangs host in process again: the `declares_through_host` return
is deleted, and the assertions listed above are back.
