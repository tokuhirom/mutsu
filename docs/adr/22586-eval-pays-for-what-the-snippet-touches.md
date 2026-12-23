# ADR-22586: A string EVAL pays for what the snippet touches, not for the whole program

- **Status**: Accepted (maintainer decision 2026-12-18); ADR-23291 (Proposed) would replace the goal of amendment 1
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22586](https://github.com/tokuhirom/mutsu/issues/22586)
- **Related**:
  - [ADR-12026](12026-precomp-hit-loads-from-facts-and-decodes-lazily.md) §2.3: the registry tables are `CowTable`s, so a
    snapshot is a reference-count bump and a table knows when it was written (`state_id`,
    `key_generation`, `shares_with`). This ADR builds on that.
  - [ADR-15760](15760-namescope-and-build-time-lowering.md): `NameScope`, the frontend's view of the names an
    `EVAL` string's calling scope declares.
  - [ADR-0115](0115-core-type-names-in-nqp-operands-fold-at-parse-time.md): the CORE type fold, which must not fold a name the unit
    binds.

## 1. Context

A string `EVAL` of a short expression costs about 3.5M instructions on main `9bc2ec4d`, whatever
the string says. Raku++ 5.12 does the same `EVAL` in about 110k. This is the whole gap on Anton's
`Brute-force-expressions-search.raku` (#21074, 10k `EVAL`s of arithmetic strings): mutsu 8.15 s,
rakudo 60.4 s, Raku++ 0.32 s.

Measured with callgrind on a profiling build, as the slope between 200 and 600 `EVAL`s of
`"3e0-4e0/5e0**6e0/7e0**8e0+$i"` in a program that declares nothing and loads no module
(per `EVAL`, inclusive):

| part | Ir | grows with |
|---|---:|---|
| `isolated_eval_unit` restore: `ComposedRoleTable::retain` x2, `ClassTable::retain_names` x2, the type-key set (~914 `FxHashSet` inserts), ~484 `Env::remove` over every registry type name | ~1.45M | registry types |
| `reset_user_subs`: ~492 `HashSet<String>` inserts of the type preseed into the parser's root scope | ~0.48M | registry types |
| `collect_eval_user_type_names` (called twice), `eval_caller_type_names`, `eval_caller_enum_value_names`, `collect_eval_user_value_term_names` | ~0.40M | registry types, enum values, env |
| `eval_scope` → `NameScope::with_caller_names`: the same names again, into a `HashMap` | ~0.20M | registry types |
| `settle_core_type_fold`: `note_bound` for every name the root scope binds | ~0.15M | registry types |
| `finish_eval_unit` | ~0.10M | the snippet |
| the parse itself (`stmt_list_inner`) | ~0.13M | the snippet |
| `validate_and_run_eval_unit` (checks and the run) | ~0.22M | the snippet, env |

About 2.7M of the 3.5M is proportional to the number of types the registry knows (about 490
with no user declaration: the builtin catalogue), and is paid again on every `EVAL` although
nothing in the registry changed between two of them. Two mechanisms produce it:

1. **The rollback restores everything, always.** After the unit runs, every role and class table
   is `retain`ed and refilled from its snapshot, and the environment entry of every registry
   type name is re-set or removed. `retain` on a `CowTable` still shared with the snapshot also
   copies it first. All of this is a no-op when the unit declared no type, which is the common
   case (`EVAL '1 + 2'`, `throws-like`, `eval-lives-ok`).
2. **The caller's names are copied, not consulted.** The registry's type names (and enum
   values, loaded modules, export namespaces) are collected into fresh `Vec<String>`s, then
   inserted one by one into the parser's root scope, into `NameScope`'s `HashMap`, and into the
   core type fold's bound set. The snippet then looks up a handful of them.

Raku++ (`src/InterpreterModules.cpp`, `evalString`) does neither: the unit runs in the caller's
environment with small guards around a few scalars, the parser is seeded from the lexical chain
only, and a type name is looked up in the registries when the snippet uses it
(`bareNameResolves`).

`EVAL` is not only a benchmark concern: roast and module test suites call it through
`throws-like`, `eval-lives-ok`, `is-deeply` and friends thousands of times per run, inside
programs that have loaded `Test` and more, where the registry is larger.

## 2. Decision

### D1. The rollback skips what the unit did not write

`isolated_eval_unit` keeps its snapshot (O(1) per table already), and after the unit runs it
compares each snapshotted type-registry table with the live one by identity
(`CowTable::shares_with` / `ClassTable::shares_with`, the same test
`routine_registry_unchanged_since` uses for the routine tables):

- A table the unit did not write is left alone: no `retain`, no `refill`, no copy.
- When none of the role, class and composition tables was written and no class failed, the
  resurrected-class repair and the method-row snapshot are skipped. The method-row snapshot
  (`user_method_rows_by_owner_name`) is taken lazily, only for a unit that may need it, or is
  replaced by the snapshot table itself (the rows live in a `CowTable` too).
- The environment restore of type names runs over what differs between the environment
  snapshot and the live environment (the entries the unit added, changed or removed), not over
  every registry type name. It is equivalent: for a name the unit did not touch, the current
  loop re-inserts the value that is already there or removes an entry that is not there.

A unit that declares something still pays for the tables it wrote, as today.

### D2. The caller's names are one shared, cached value

The names an `EVAL` snippet may use from its calling scope become one value, `CallerNames`
(defined in `mutsu-syntax`, held by `Arc`), in two layers:

- **The world layer**: registry type names (classes, roles, enums, subsets), enum values bare
  and qualified, loaded module names and export namespaces. It depends only on tables that
  carry a write stamp (`key_generation` / `state_id`), so the interpreter caches it and rebuilds
  it only when a stamp moved. Between two `EVAL`s that declare nothing it is the same `Arc`.
- **The lexical layer**: what the calling scope adds (lexical packages in the environment,
  constant and sigilless terms, user subs, operators). It is built per call, as now, and costs
  O(lexical scope), which is what Raku++ pays too. It is filtered by the same REPL-session and
  module-visibility rules as today (`session_hidden_type_names`).

The parser and the frontend read the layers instead of copying them:

- `reset_user_subs` no longer inserts the type and value-term preseed into the root scope. The
  root scope keeps a reference to the `CallerNames`, and the few lookups that ask "is this a
  declared type / term" (`user_ops.rs`, `pragma_preseed.rs`, `module_exports.rs`) fall through
  to it after the scope stack. The two sites that iterate every user type name chain the layer
  in.
- `NameScope::with_caller_names` keeps the `Arc` and resolves a name in it on lookup, instead of
  building a `HashMap` of every name. The `is_setting_term` filter becomes a check at lookup.
- `settle_core_type_fold` stops calling `note_bound` for the layer's names: `fold` asks the
  layer whether a foldable name is bound by the caller (a set lookup of the ~80 foldable names,
  not an insert of every caller name).

Operators and user subs stay eager: registering one derives operator-table state (precedence,
associativity, prefix/postfix sets) that the tokenizer reads before any name lookup, and they
are proportional to what the program declares, which is small (they are not in the hot rows of
§1). They go into the lexical layer and are revisited only if measured.

Lazy lookup into the interpreter (a callback from the parser into the live registry and
environment, as Raku++ does) is not chosen. The parse runs `BEGIN` blocks and loads modules
while the interpreter is borrowed by the loader; a callback re-entering it is a new borrow
hazard. A cached world layer gives the same amortized O(1) per `EVAL` in the steady state
without that hazard. The `CallerNames` interface (a lookup, not a set) keeps a later move to a
real resolver open.

### D3. Each piece of name collection runs once per `EVAL`

`parse_and_eval_unit` collects the registry type names twice
(`collect_eval_user_type_names` directly and inside `eval_caller_type_names`) and hands the
parser and the frontend separate copies. With D2 both receive the same `CallerNames`.

### Behavior

No visible behavior changes. The set of names an `EVAL` snippet sees as declared is exactly
the set it sees today; only where it is stored and when it is computed change. The rollback's
result is the same table state; only the no-op parts are skipped. Thread safety is unchanged:
the restore still merges under one write guard when it writes ([ADR-17216](17216-one-program-world-shared-by-every-thread.md)), and a table another
thread wrote during the unit is not "unchanged", so it takes the full path.

### D4. Correctness of the rollback when the unit does declare

The fast paths change only what happens when nothing was written; a unit that declares, augments
or fails takes the full restore it takes today. What keeps that true:

- **The decision is made from the tables, never from the source.** D1 does not ask "did the
  snippet contain `class`?"; it asks whether each snapshotted table is still the very table it
  was. Any write through `DerefMut` (a declaration, an `augment`, a `BEGIN`, a module the unit
  loads, another thread) replaces the `Arc` and sends that table down the full path. A class
  whose declaration died (`eval_failed_classes` non-empty) or an `EVAL`-local role
  (`__mutsu_eval_role::*` in the environment) forces the full path for every table.
- **A switch back to the old behavior.** `MUTSU_EVAL_FULL_RESTORE=1` (read once per process)
  disables D1's skip and D2's sharing: every `EVAL` takes the full restore and the eager name
  copies, exactly as before. It exists to bisect a suspected regression in one command, and is
  removed by a later PR once the fast paths have been on `main` for a release.
- **A debug-build equivalence check.** In `debug_assertions` builds, when D1 decides a table is
  unchanged, the full path's result for that table is computed too and asserted equal (same key
  set, same entries); when D2 hands the parser a `CallerNames`, its name set is asserted equal to
  the vectors the eager collection would have built. `cargo test` and the gate's debug `prove`
  runs therefore exercise both paths on every `EVAL` in `t/` and roast.
- **A focused test file** (`t/` under the `EVAL` category) pins the rollback cases, each followed
  by a second `EVAL` and a caller-side check that the declaration did or did not leak, and run
  once more under `MUTSU_EVAL_FULL_RESTORE=1` with the same expected output: a class, a role, an
  enum, a subset and a `sub` declared in the snippet; `my class` in the snippet; `augment class`
  of a caller class; a class whose trait or `BEGIN` dies; a role returned from the `EVAL`
  (`EVAL 'role R {}; R'`); a nested `EVAL` that declares inside one that does not; an `EVAL` that
  `use`s a module; and an `EVAL` that declares nothing between two that do (the stale-cache
  case for D2's world layer).
- The existing `EVAL`-heavy suites stay the regression net: roast S04, S12, S32-exceptions,
  `t/modules`, and CI's `rakuast-frontend.sh eval-check`.

### D5. The goal: Brute-force faster than both rakudo and Raku++

#22586 closes when `Brute-force-expressions-search.raku` runs faster on mutsu than on both
rakudo and Raku++ on the same machine (Raku++ 5.12: 0.32 s; rakudo 60.4 s), which needs a
per-`EVAL` cost at or below Raku++'s, about 110k Ir for the arithmetic string. D1-D3 reach about
0.6M; the rest is fixed per-unit setup that does not depend on the registry. The directions for
it, each measured and designed in its own PR (or ADR, if it turns out to change a decision):

- **A lean path for a unit that is a pure expression.** Most benchmark and test `EVAL`s declare
  nothing, `use` nothing and have no phaser. Such a unit needs none of the compunit machinery
  `validate_and_run_eval_unit` sets up (phaser reordering, preludes, the CHECK-time scans over
  the environment, Pod and doc tables, caller frames for `CALLER::`). The check that a unit
  qualifies is made on the parsed tree; anything else takes the full path.
- **Save and restore only what the unit can change.** The per-`EVAL` saves of the doc tables,
  pragma flags and the `&name` shadow lists become O(1) guards or lazily taken copies.
- **A parse and compile cache keyed on the source text** plus the identity of the caller names
  and the language version, for units that qualify as pure expressions (no `BEGIN`, no
  declarations, no `use`): a repeated string skips the parse and the compile. Whether
  Brute-force repeats strings decides how much this buys there; `throws-like` / `is-deeply` loops
  in test suites do repeat.
- **A cheaper parser entry.** Resetting the parser's thread-local unit state is itself a fixed
  cost per parse; a unit with no `BEGIN` can reuse a cleared state instead of rebuilding it.

## 3. Consequences

- Expected per-`EVAL` cost for a snippet that declares nothing after D1-D3: the parse, the
  checks and the run, plus O(lexical scope). From §1 that removes about 2.7M of 3.5M Ir, leaving
  roughly 0.6M. That is an intermediate stage, not the goal (see D5 for the goal and §5 for the
  steps after it).
- The cost no longer grows with the size of the program for the common `EVAL`, so a test file
  that loads several modules gains more than the benchmark.
- New invariant to keep: a table that `isolated_eval_unit` snapshots must be a `CowTable` (or
  have an identity/stamp test), or D1's skip would miss its writes. A registry table added
  later and written by an `EVAL` must be added to the comparison; the existing list of
  snapshotted tables is where that happens.
- The world-layer cache is keyed on stamps that already exist. If a table without a stamp is
  ever added to the layer, it needs one.

## 4. Alternatives considered

- **Undo journal** on the registry (record each write the unit makes and undo it). Precise and
  O(writes), but every registry write path would have to log, including the many that never run
  inside an `EVAL`. The `CowTable` identity test gives the same result for the common case (no
  write) at no cost to other paths, and the full restore stays for the rare unit that declares.
- **Lazy resolver callback** (Raku++'s way): see D2, rejected for the re-entrancy hazard; the
  interface keeps it possible.
- **Caching the whole preseed vectors only** (keep copying into the parser scope, but build the
  vectors once): removes ~0.4M of the 2.7M. The inserts into the parser scope, `NameScope` and
  the fold would remain.

## 5. Plan

1. D1 (rollback skip) alone, with the callgrind slope before and after. It touches only the
   runtime.
2. D2 + D3 (shared caller names): `CallerNames` in `mutsu-syntax`, the fall-through lookups,
   `NameScope` and the fold; the runtime builds and caches the world layer.
3. Re-profile, then the D5 directions in order of measured gain, until Brute-force beats
   rakudo and Raku++.

Steps 1 and 2 each carry D4's checks for what they change: the switch, the debug-build
equivalence assertion and the focused test file land with step 1 and are extended by step 2.
Each step lands as its own PR with the slope numbers, and runs the gate including `t/modules`
and the `EVAL`-heavy roast directories (S04, S12, S32-exceptions), plus a sample of the
`rakuast-frontend.sh eval-check` files that CI runs.

## Amendment 1 (2026-12-18, Accepted 2026-12-19 JST): lean compile for pure units, a faster parser, and a revised goal

### Where D1-D5 left it

D1-D3 and the D5 slices so far (#22605 … #22678) took the arithmetic `EVAL` from 3.53M to
about 385k Ir, and Brute-force from 775k to 579k Ir per candidate. In wall time that is about
120-160 µs per `EVAL`, against ~5 ms for rakudo and ~32 µs for Raku++. What is left of one `EVAL`
of `"3!+45e0/6!-7e0**89"` (callgrind slope, profiling build, inclusive):

| part | Ir |
|---|---:|
| parse (`parse_program_unfinalized`) | ~113k |
| `finish_eval_unit` (RakuAST finalization, Whatever marking, type qualification) | ~31k |
| compile (`compile_block_value_opts`) | ~99k |
| run (the `!` calls and the arithmetic) | ~77k |
| everything else (isolation, environment drop, preludes, method entry) | ~65k |

No single function is above ~4% of this. Each slice since #22658 bought 1-6%. Reaching Raku++'s
~110k would take a front end dedicated to arithmetic strings: a second parser for a grammar
subset. That would be an optimization for one benchmark shape, and its maintenance cost does not
pay for itself. This amendment rejects it (see *Alternatives*). It works on parts that every
program uses instead, and it revises D5's goal to match.

### D6. A pure-expression unit compiles without the declaration machinery

A unit that is a pure expression (`is_pure_expression_unit`) declares no variable, routine,
type or phaser, and it holds no block. For such a unit the compile skips:

- the pre-scans that look for those things (rebound scalars, retry, outer writes, `use lib`
  paths, typed `my` hoisting),
- the per-chunk free-variable and environment-sync analysis (`compute_needs_env_sync`): its only
  free names are the operator routines it calls,
- the flattened static view of the caller's environment.

The emitted code is the same as today's. Debug builds compile both ways and assert that the op
sequences are equal. This applies to every pure-expression `EVAL`, including the ones from
`throws-like`, `is EVAL(...)` and REPL-style use, not only to arithmetic strings.

### D7. The parser's per-position cost goes down for every program

The parse is the largest single part (~113k Ir), and it is the same parser every program and
module load runs. Its profile, after #22670, splits as:

- **Term parsing**, about half of the expression's ~52k: number literals, the postfix loop with
  its user-operator probes, and the parse memo's store of each term.
- **Per-unit parser setup** (~25k): memo table resets, the statement memo, the unit passes and
  the sink walk. These are paid once per parse, so a short `EVAL` and a small module both pay
  them in full.
- **The level descent** itself, from the ternary down to `prefix_expr`: only about 3-5k. Stage 1
  of ADR-19807 made each level's miss cheap.

So D7 works on the first two. ADR-19807 stage 2 (the precedence-climbing loop) is **not** part
of this plan: it would save about 1% of an `EVAL` for a large rewrite of the expression levels
that must keep every error message byte-identical. The first D7 step drops the sink walk of an
`EVAL`'s value statement, whose "Useless use" worry was built and then thrown away (−8k).

Each step is measured on Brute-force and on the parse-heavy rows of the bench set
(`bench-threads-serial` Ir/byte, module load times), and lands as its own PR.

### D5 revised: the goal

#22586 closes when:

1. Brute-force on mutsu is faster than on rakudo (it already is, by about 40x), and
2. an arithmetic `EVAL` such as `"3!+45e0/6!-7e0**89"` costs at most **330k Ir** (from 3.53M),
   measured as the callgrind slope on a profiling build, and
3. D6 has landed.

The Raku++ gap that remains then, about 3x on Brute-force's `EVAL`, spread over general parse,
compile and call costs, is tracked as general call-path and parser work (#18267,
#22600), not as a goal of this issue.

### Expected effect

From a first prototype of D6 and the profile above:

- D6: skipping the caller's term-name seed measured −7k Ir per `EVAL` (Brute-force 579k → 572k
  per candidate). The env-sync analysis (~9k) and the declaration pre-scans (~5k) are the rest
  of what a pure unit can skip, so D6 is about −20k in total. The compile's remaining ~75k is
  general expression and call compilation (a user operator call costs ~7k to compile), and it
  is shared with every program.
- D7: term parsing and the per-parse setup, an estimated −20-40k (the sink walk alone measured −8k).

Together they bring an `EVAL` from ~385k to roughly 315-335k Ir. Below that, the work is the
general per-call compile and run cost.

### Costs and risks

- D6 adds a second compile entry for a subset of units. The debug equivalence assertion checks
  every pure-expression `EVAL` the test suites run, and the gate runs those suites in debug
  builds.
- D7's steps are ordinary parser changes, each behind the gate's parse and error-message
  suites; none changes what a program parses to.

### Alternatives considered

- **A dedicated parser for name-free arithmetic sources.** This was the first draft of this
  amendment. It would reach about 170-200k Ir per `EVAL`, but only for arithmetic strings, at the
  cost of a second parser for a grammar subset. It is rejected as a single-benchmark
  optimization.
- **A parse/compile cache keyed on the source** (listed in D5): Brute-force's candidates are
  unique after `.unique`, so it buys nothing there. It may still pay for test suites.
- **Evaluate pure expressions directly, without compiling**: it would duplicate the VM's operator
  semantics, so it is rejected for the same reason.
