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

## 7. Amendment (Accepted, 2026-12-03, #20096): code a slang action compiles at parse time sees its position's lexical scope

**Status of this amendment:** Accepted (approved by the maintainer, 2026-12-03; mechanism A).

### 7.1 Context

#20095 composes a package when the parser closes it (slice 2) and performs a top-level `use`'s
import at parse time (ADR-17558 §7.19). With those in place, hosting declarator slangs in process
still fails two of Qwiratry's files. Both failures have the same cause: **code a slang action
compiles at parse time does not see the lexical scope of the production's position.**

Qwiratry's `mold` action compiles the mold's `when` and `do` blocks with
`RakuAST::Block.to-begin-time` + `.meta-object` (`Qwiratry::Mold::Compiler.compile-blockoid`), and
its `wrapper` action does the same. mutsu builds those code objects in the program interpreter's
parse-time environment, which differs from the position's scope in two ways:

1. **Imports.** Since §7.19 a parse-time import binds into the program unit's lexical import set,
   so that module code never sees it. A block compiled outside that set cannot resolve the imported
   `⪪⪪` / `∩` operators. Effect: `mold-when-query`, with the route on, extracts no when-query.
2. **Enclosing-block lexicals.** In
   `subtest { my $match-called = False; transformer T { wrapper MOLD_MATCHER { $match-called = True; … } } … }`
   the wrapper block binds a parse-time copy of `$match-called`, so the variable the subtest block
   creates when it runs never changes (`wrapper-system` test 2).

Rakudo compiles the same block against the static scope at the production's position. Imports are
in that scope. An outer lexical the block names resolves at call time through its outer's frame:
an un-cloned code object uses the outer's most recent invocation (`p6capturelex` / the static
chain). The replay passed both tests only because it ran the action at run time, inside the
subtest's frame.

### 7.2 Decision

A code object a slang action makes at parse time, from code of the unit
(`RakuAST::Block`/`Sub` `.meta-object`, `to-begin-time`, `EVAL` of an attached node), is compiled
**as code of the unit at the production's position**:

- **Names.** It resolves against the lexical import set of the scope it stands in, the same set its
  position's statements compile against (`defer_unit_lexical_use_sets` / the scope's set id), so it
  sees the unit's imports and nothing a module imported.
- **Outer lexicals.** They resolve **at call time through the enclosing scope's current frame**
  (mechanism A below): the most recent live frame of the block or routine the production stands in,
  else the unit's mainline frame, as rakudo resolves an un-cloned code object's outer lexicals.

### 7.3 The two mechanisms compared

**A. Resolve through the outer's current frame at call time.** The minted code object records its
static outer: the scope id of the block or routine the production stands in. Each scope's frame,
while it runs, is published in a per-scope "current frame" slot, pushed on entry and popped on
exit (the same discipline as a `state`/`ENTER` scope). The object's free lexicals are looked up
there when it runs.
- *Soundness:* this is rakudo's semantics, with one difference: rakudo also falls back to the
  static (BEGIN-time) value when the outer is not running, and this mechanism does the same, using
  the parse-time value (§2.3(1)). It needs no analysis of who writes the variable, so it cannot miss
  a write (AGENTS.md "Gain and risk": a cell-sharing mechanism, not a snapshot).
- *Flakiness risk:* the "most recent frame" is ambiguous only where it is ambiguous on rakudo too:
  recursion, and two threads running the same scope. There, rakudo gives the latest invocation, and
  so does this mechanism. The per-scope slot is per thread (a frame belongs to the thread that
  entered it), so no cross-thread race is introduced. The result is deterministic for a given
  execution.
- *Cost:* a push/pop per entry of a scope that has a minted object standing in it (none for every
  other scope: the slot exists only where the parse recorded such an object), plus a name lookup
  per access from the minted object, the same cost an `EVAL`'d closure pays today.

**B. Declared-ahead cells (ADR-17472 §5).** At parse time, each enclosing lexical the object names
gets a shared container, and the unit's own declaration of that variable binds the same container
when it runs (`declared_ahead_vars::rewrite`).
- *Soundness:* exact for a variable declared once (the unit's top level). For a variable of a block
  that runs more than once (a loop body, a routine called twice, a `subtest` block called per
  test), every entry of the block would share **one** container. A value one iteration leaves would
  be visible to the next. Rakudo gives each entry a fresh variable and lets the un-cloned closure see
  the latest one. That is a silent wrong answer whenever the re-entered scope's variable is
  initialised from something per-entry.
- *Flakiness risk:* deterministic, but the shared container is also shared between threads running
  the block, which turns a per-entry variable into cross-thread shared state. That is a new data race
  the program did not write (ADR-12814's line: a race the program did not create must not appear).
- *Cost:* none at run time.

**Recommendation: A.** It is the semantics rakudo has. B is only right for the unit's top level, so
it would be one more mechanism with a correctness boundary that an analysis has to police, which is
what AGENTS.md's "Gain and risk" warns against. A also covers the top level (the mainline frame is
the outer's current frame there), so it needs no second path. B's only advantage is run-time cost,
and that cost falls only on scopes that hold a parse-time minted object.

### 7.4 Consequences

- With 7.2 in place, declarator slangs host in process: the `declares_through_host` route to the
  activation interpreter is deleted. The seven assertions #20030 removed come back in that PR
  (`slang-declarator-action-at-parse-time.t` ×2, `slang-declarator-proto-at-parse-time.t` ×5),
  along with Qwiratry 11/11, Grammar::BNF 5/5 and EEL next to rakudo.
- The three replays and the activation interpreter are deleted once `$*CU`'s re-parse no longer
  starts it (#17558), as ADR-17558 §7.19(c) lists.
- Parse-only paths are unaffected: no loader means no slang host and no minted objects (§2.5).

### 7.5 Implementation note (2026-12-03)

- **The minted code's unit.** A `.meta-object` a slang action takes during an in-process production
  runs under the `ReplayUnitGuard` that the replay path already used (`at_parse_position` in
  `src/runtime/slang_host_inline.rs`), stamped with the source file of the unit being parsed. A
  closure the tree builds then belongs to that unit, whichever module's code asked for it, so it
  sees the operators and imports the unit has in scope.
- **Parse-time import.** §7.19's "keep the run-time import when the unit declared an imported
  name" read the parser's scope tables after the `use` had registered its own exports there, so a
  module whose operators the parser registered (Qwiratry::Query::Slang) never imported at parse
  time. The check now reads the routines the scope declared before the `use`
  (`scope_own_routine_names`).
- **Outer lexicals (mechanism A).**
  - Keys: the parser records each scope's statement-level `my`/`state` declarations by the start
    offset of the declaring statement (`src/parser/stmt/simple/outer_vars.rs`), and an in-process
    hook snapshots the variables visible at its production.
  - Mint: a minted routine or block asks for the declarations of the scalars it names
    (`crate::outer_frame_vars`), and its body starts with `my $x := __mutsu_outer_var(file, from)`.
  - Compile and run: the unit's compile emits `OpCode::PublishOuterVar` after a requested
    declaration. Each run of it promotes the slot to a shared cell and publishes it as the
    declaration's latest container on the running thread. A call before the outer scope has run
    on the thread gets one container per declaration, standing for the static value.
  - Not covered yet: an `@`/`%` variable keeps the parse-time copy, and a declaration that is not a
    statement of its own (`foo(my $x)`) has no key.
- **Composition order.** The compose trigger records which packages ran a declarator action in their
  body. A per-statement action count missed an action the parse ran in an attempt it backtracked
  from. It tests package-block nesting only (`in_package_body`), not the unit package, which a cold
  export scan can leak into the importer (#20130).
- **Built-in operator protos.** A `use` whose module exports a `proto` of a built-in operator kept
  its run-time import: the registry path of a parse-time import lost the proto's shadowing of the
  core operator (#20131). Resolved 2026-12-04: such a `use` imports at parse time like any other.
  The registry path now recognizes a bare file's own `proto` (registered under `GLOBAL::name`), and
  it reads the protos it installs before it shadows the target family, whose `GLOBAL::name` key
  that proto shares.

### 7.6 Implementation note (2026-12-03): a module's own compile (slice 4)

- **Trigger.** A module's compile parses with its own parse kind (`ParseKind::Module`,
  `parse_module_with_loader`). A package of it whose body ran a declarator action composes when the
  parser closes it, as the program's does, and a module's declarator slang is hosted in process.
  Only an `EVAL`'s keeps the activation interpreter's host.
- **Package.** The compose registers the declaration under the parser's statement package, so a
  `unit module M;` declares `M::Name`. What the compose's `use`s import lands in the shared env,
  which the module's load hands to the module's own scope with the rest of its parse's loads.
- **Header.** A package with a header (`is export`, `:ver<..>`) is the declaration inside the
  header wrapper (`package_header::declaration`); the header's statements run with the unit. This
  also fixes the program's parse, where an exported package did not compose.
- **Precompilation (§2.6).** A module whose parse ran a declarator action or composed a package
  caches neither its AST nor its bytecode (`compile_time_loader::with_parse_effects`): a cache hit
  would skip the action, and the composed type object is live. The count is per parse, so a module
  that only loads such a module stays cacheable.

### 7.7 Implementation note (2026-12-03): an `EVAL`'s parse

- An `EVAL`'s parse has its own kind (`ParseKind::Eval`) and composes its packages like a module's
  compile: under the parser's statement package, if its code declares one, and otherwise under the
  package the `EVAL` runs in.
- A module's compile or an `EVAL`'s parse may run inside a running frame (`require`, an `EVAL`
  call), so the compose runs its declaration with `run_nested`, which leaves that frame as it was.
- The `EVAL`'s redeclaration check (`check_eval_class_redeclarations`) takes a package its own parse
  composed (`DispatchState::eval_unit_composed`) for the declaration itself.
- A `Str.AST` unit's parse does not compose yet: its declarator slangs keep the activation host.
