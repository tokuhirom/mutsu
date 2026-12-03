# ADR-19959: A package is declared and composed when the parser closes its body, and the unit adopts it

- **Status**: Accepted (approved by the maintainer, 2026-12-02, as the follow-up to #19948)
- **Date**: 2026-12-02
- **Issue**: [#19959](https://github.com/tokuhirom/mutsu/issues/19959), sub-issue of
  [#17558](https://github.com/tokuhirom/mutsu/issues/17558); found through
  [#19948](https://github.com/tokuhirom/mutsu/issues/19948)
- **Related**: ADR-17558 (parse-time loader, §7.12 slice 5b), ADR-19903 (minted routine
  meta-objects), ADR-17472 (a package node declared ahead of `EVAL`), ADR-0134 (BEGIN-time
  prologue), ADR-13370 / ADR-17243 / ADR-17741 (the slang replays)

## 1. Context

Rakudo declares a package when the parser reaches it, and composes it when the parser closes its
body. The package's HOW then runs `compose` at parse time. Its traits apply then too. A slang
production inside the body runs its action right before that compose, and after the composes of
the packages above it in the source. Several distributions depend on that interleaving:

- **Qwiratry.** Its `mold` action registers each mold into a registry. Its `transformer` HOW
  takes the pending molds in `compose` and clears them. On rakudo the order is
  `REGISTER TOP@22, COLLECT TOP, REGISTER TOP@42, COLLECT TOP, …`.
- **Grammar::BNF.** Its `bnf-grammar` package-declarator action installs a grammar, and sometimes
  a stub package around it. A later `bnf-grammar Outer` replaces the stub `Outer` that
  `bnf-grammar Outer::Leaf` created.

mutsu declares and composes every package only when the unit runs (`RegisterClass` and its
siblings, `decl_plan::compile_class_body_plan`), after the whole parse. ADR-19903 ran declarator
slang actions in process at parse time, so every action ran ahead of every compose.

- In Qwiratry, the first transformer collected the molds of the whole file and the later ones
  collected none.
- In Grammar::BNF, run-time package registration re-created the stub `Outer` over the grammar.

#19948 sent these slangs back to the activation interpreter and the run-time replays. Those put
each action just before its package's run-time compose, which keeps rakudo's relative order.

Until packages compose at parse time, then:

- the activation interpreter and the three replays (`slang_action_replay`, `slang_class_replay`,
  `slang_declarator_replay`) cannot be retired, so ADR-19903 §2.3 and the #17558 campaign stall;
- a slang whose action roles are lexical to its module cannot work, because the replay cannot name
  them;
- a parse-time `BEGIN` cannot see a package the unit declared before it (ADR-17558 §7.12 keeps such
  a `BEGIN` in the prologue).

## 2. Decision

### 2.1 Declaring at parse time

When the parser finishes a package declaration of the program or of a module's compile, it hands
the declaration to the loader (`CompileTimeLoader`). That covers `class`, `role`, `grammar`,
`module`, `package`, a `knowhow`, and an `EXPORTHOW::DECLARE` or slang package declarator.

The program interpreter then:

- lowers the declaration on its own, as ADR-17472 declares a package node ahead of `EVAL`;
- runs its registration: the type object, its traits, its attributes and methods;
- runs its HOW's `compose`.

A failure there is the compile error at the declaration (`X::Comp`), as on rakudo. A package
nested in another is declared when its own body closes, so an inner package composes before the
outer one, as on rakudo.

### 2.2 Adoption

The registration records the type object on the declaration node, keyed by its origin, as
ADR-19903 §2.2 records a minted routine.

When the unit runs, a declaration that was declared at parse time:

- **is not registered or composed again.** Its statement becomes the recorded type object, and its
  body's run-time part runs. For a body of declarations, that part is only the methods' closure over
  the current frame (`capture_declared_method_envs`, as the static re-entry of
  `registration_class_site.rs` does today).
- **inside a block or a routine binds the same type object on every entry.** That is rakudo's
  `f() === f()`, which `registration_class_site.rs` already provides for a purely declarative body.

### 2.3 What a parse-time declaration can see

A package's methods and traits can name four kinds of thing:

1. **The unit's lexicals.** They are bound to the unit's static cells: the shared containers of
   ADR-17472 §5, or ADR-0134 §2.2's static state. The unit's own declaration of each variable later
   binds the same cell (`declared_ahead_vars::rewrite`).
2. **The unit's routines.** These need routines declared at parse time too. That is the same
   groundwork as passing a `&sub` to a slang's `use` (#17558): a unit-level `sub` is installed
   when the parser finishes its declaration, and the unit adopts it like a minted routine.
3. **Imported symbols.** These are loaded already by the parse-time loader.
4. **Packages declared earlier.** These were declared by §2.1.

Until (1) and (2) cover a given declaration, it keeps run-time registration. That is the
transitional rule, the same shape as ADR-17558 §7.12's closed `BEGIN`. A declarator slang hosted in
process inside such a package would run ahead of its compose, so while any declaration of the unit
may fall back, those slangs keep the activation interpreter. The in-process route of ADR-19903
comes back slang by slang only where every package that can contain its productions is declared at
parse time.

### 2.4 Slangs

With §2.1 in place, a declarator slang's action runs in process at parse time. The enclosing
package composes right after, in rakudo's order. ADR-19903's minting and adoption become the only
route, and the activation interpreter and the three replays are deleted in the same campaign
(ADR-19903 §2.5). A package-declarator action that installs packages (Grammar::BNF) installs
into the same registry the unit's own declarations now use at parse time, so a later declaration
replaces or extends what it installed, as on rakudo.

### 2.5 Analysis never executes

Parse-only paths (`--dump-*`, `crates/mutsu-lsp`, `src/analysis/`) push no loader, so they declare
nothing at parse time and keep the run-time registration path (ADR-17558 §2.5). A test pins this.

### 2.6 Precompilation

A module whose compile declared packages at parse time has those types in the interpreter that
compiled it. mutsu's precomp stores code, not object graphs (ADR-12026). So a module whose
compile adopted a parse-time type is not cached, as ADR-19903 §5 does for minted routines, until
precompilation can carry it.

## 3. Consequences

- The ordering slang actions observe matches rakudo, including a custom HOW's `compose` and a
  package installed by an action.
- A parse-time `BEGIN` can name a package declared before it. The §7.12 prologue-effect flag no
  longer has to hold back a `BEGIN` because of a package.
- A package's `compose` errors are reported at compile time, as on rakudo, instead of at run time.
- Every class declaration of the program is registered during the parse. That costs no more than
  the run-time registration it replaces, since the unit adopts instead of registering again, but it
  moves the cost from run time to compile time. Startup rows have to be measured, and no row may
  regress beyond noise.
- A program whose run time does not reach a declaration (one in a never-called routine) now
  composes it anyway, as on rakudo.

## 4. Alternatives

- **Keep the replays (#19948).** This is the current state. Each action runs on a second
  interpreter and is replayed. Lexical slang roles cannot work, and the dual mechanism stays.
- **Route only the shapes the replay can run** (`our` action roles, package-declarator
  productions) to the replay, and keep the rest in process. No shape that worked before #19923
  regresses, but the split follows a mechanical criterion rather than semantics, and both routes
  remain until this ADR lands.
- **Defer an in-process action's side effects to run time.** An action is arbitrary code, and its
  AST result is needed at parse time, so its effects cannot be separated from its run.

## 5. Implementation plan

1. Unit-level `sub` declarations are installed at parse time and adopted (the `&sub` `use`
   argument case of #17558).
2. Top-level package declarations of the program whose bodies name only what §2.3 allows are
   declared at parse time and adopted. A test pins Qwiratry's interleaving
   (`t/lang/parsing/slang-declarator-action-before-compose.t`) with the slang in process.
3. Packages in blocks and routines, through the static re-entry path.
4. A module's own compile.
5. Declarator slangs back in process, then deletion of the activation interpreter and the three
   replays (ADR-19903 §2.3).

Each slice is checked against Qwiratry and Grammar::BNF next to rakudo, and against the slang `t/`
files on a cold precomp cache.

## 6. Open questions

- **Stubs.** A stubbed package (`class C { ... }`) declared at parse time, then completed by a
  later declaration: rakudo composes only the completion. Does adoption have to key by name as
  well as by origin?
- **Augment.** `augment class` at parse time needs `MONKEY-TYPING`'s checks at parse time.
- **Precompilation.** How a cached module carries parse-time types (§2.6).
