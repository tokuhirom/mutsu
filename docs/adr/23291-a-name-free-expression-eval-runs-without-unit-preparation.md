# ADR-23291: A name-free expression EVAL runs without unit preparation

- **Status**: Accepted (maintainer decision 2026-12-23); amendment 1 accepted 2026-12-31
- **Deciders**: tokuhirom, Claude
- **Issue**: [#23291](https://github.com/tokuhirom/mutsu/issues/23291)
- **Related**:
  - [ADR-22586](22586-eval-pays-for-what-the-snippet-touches.md). This ADR replaces the goal of
    its amendment 1 ("D5 revised": the remaining Raku++ gap is not a goal). D1-D4, D6 and D7 stay,
    and so do the alternatives it rejected.
  - [ADR-10723](10723-rakuast-is-the-frontend-ir.md): every unit goes through RakuAST. This ADR makes one
    exception, under the condition in D2.

## 1. Context

Amendment 1 of ADR-22586 ended the work on small `EVAL`s at 330k Ir, because closing the gap to
Raku++ seemed to need a second parser for arithmetic. Two things changed:

- The maintainer's goal is now that mutsu is faster than Raku++ on **every** benchmark of Anton's
  suite (#21074). Brute-force, about 10,000 `EVAL`s of strings such as `3e0-4e0/5e0**6!`, is the
  one where mutsu is furthest behind.
- A profile of a trivial `EVAL "3"` shows that the cost is not the grammar. mutsu spends 53k
  cycles on it and Raku++ 12k, and about half of mutsu's is preparation, checks and cleanup around
  the parse, compile and run. Per term of the expression mutsu is already as fast as Raku++.

A prototype prices each part (cycles per `EVAL`, 9,856 fixed expressions, PGO build, one core):

| cumulative stage | cycles |
|---|---:|
| today | 151k |
| no unit preparation, snapshots or declaration checks (D1) | 98k |
| no RakuAST finalize (D2) | 82k |
| reused `Compiler` (D4) | 73k |
| a statement starting with a digit skips the declarator parsers (D5) | 70k |
| Raku++ 5.12 | 74k |

It uses the same parser, compiler and VM as every other unit. On about 1,200 expressions,
including malformed ones, it gave the same values, exception types and first message lines as the
full path.

## 2. Decision

### D1. The expression lane

A string `EVAL` takes the lane when both hold:

- **Before the parse**, the source names nothing (`source_names_nothing`): no identifier, sigil,
  quote, block, comment or pod. It can only hold numbers, operators, parentheses and spaces.
- **After the parse**, the unit is a pure expression that calls only operators
  (`is_pure_expression_unit`, `calls_only_operators`).

Such a unit cannot declare, import, or refer to anything but operators. The lane therefore skips
the type and routine snapshots and their restore, the pod and documentation tables, the preludes,
phaser reordering, the declaration and name checks, and the lexical cleanup. The check that
judges operator arguments (`check_eval_static_refutations`) still runs.

When the source does not qualify, when its parse fails, or when the `EVAL` has a `:context`,
`:check`, `:filename` or `:lang` argument or runs in a REPL session, the full path runs from the
start, and it makes the diagnosis. Nothing has been executed at that point.

### D2. RakuAST: skipped only when nobody can see it

The lane compiles the parser's statements directly instead of first finalizing them through
RakuAST. The condition for this, set by the maintainer, is: **whenever a RakuAST is needed, it is
always produced, in the same form as rakudo's.**

- **Everything that hands out a tree keeps its own path**: `Str.AST`, `EVAL` of a RakuAST node,
  `.DEPARSE`, slangs, and `$*CU` while a unit compiles. None of them enters the lane, so their
  trees cannot depend on it.
- **An `EVAL` that could expose its own tree does not qualify.** The unit's tree is visible only to
  code that runs while the unit compiles, and a name-free source can spell none. If a new way to
  observe the tree of a running `EVAL` is added, the lane must decline for it.
- **Debug builds always build the tree.** They finalize the unit through RakuAST too and assert
  that the lowered statements equal the ones the lane compiled. Every lane `EVAL` in `cargo test`,
  `t/` and roast checks this.
- **Tests pin the form.** A test compares `.AST.raku` and `.DEPARSE` of the lane's expression
  shapes with output recorded from rakudo, and checks that `$s.AST.EVAL` and `$s.EVAL` agree.

Known differences of `Str.AST` from rakudo exist outside the lane (#23294) and are fixed there.

### D3. The EVAL's frames stay visible

The prototype drops the frames an `EVAL` puts around its unit. The real lane keeps what a
program can observe:

- A unit that can run user code (it calls a user operator, or the program overrides a built-in
  operator) gets the same `CALLER::` frames, unit name (`EVAL_<N>`), `callframe` entries and
  backtrace frame as today.
- A unit that cannot run user code has no observer while it runs. If it throws, it has had no
  side effect, so the full path runs it again and produces the exception with its frames.
- The `EVAL_<N>` counter advances for every `EVAL`, as today.

### D4. The compiler is reused

The lane keeps one `Compiler` per thread for its units. A pure-expression unit leaves no state in
it except the emitted chunk, which it hands out. Debug builds compile with a fresh `Compiler` too
and assert that the ops and constants are equal.

### D5. A statement that starts with a digit is an expression

The statement parser tries the expression first when the statement starts with an ASCII digit,
because no declarator or control statement can. If the expression fails, the statement table runs
as today and makes the error message. This applies to every program, not only to `EVAL`.

### Goal

#23291 closes when Brute-force is faster on mutsu than on Raku++, measured as the median of
interleaved runs on PGO builds. The expression-building half of the benchmark (#23292, #23293) is
part of reaching it.

## 3. Consequences

- `EVAL` of short arithmetic gets about twice as fast. Other `EVAL`s only gain D5.
- There is a second, short route through `EVAL`. It shares the parser, compiler and VM, so it adds
  no second meaning for any operator. What it can get wrong is skipping a step that mattered,
  which the debug-build comparisons in D2 and D4 look for.
- D3 costs something the prototype did not pay, and every Brute-force `EVAL` with a `!` pays it.
  The margin over Raku++ on the `EVAL` part is only about 5%, so D3 is measured first when this
  is implemented.
- A step added later to the full `EVAL` path must state whether a name-free expression needs it.

## 4. Alternatives considered

- **Keep the RakuAST finalize in the lane.** It costs about 16k cycles per `EVAL`, which puts the
  `EVAL` part back behind Raku++. Making the finalize itself that much cheaper would also work and
  would help every unit; nothing here prevents it, and the lane can then drop D2.
- **A dedicated arithmetic parser, a cache keyed on the source, evaluation without compiling**:
  rejected for the reasons in ADR-22586 amendment 1. The measurements show they are not needed.
- **Make the full path cheap enough instead.** The preparation is many small steps that each exist
  for a declaration, name or import. Removing them one at a time bought 1-6% each in ADR-22586;
  deciding once that none applies removes a third of the cost.

## Amendment 1 (Accepted, 2026-12-31): the lane takes units that only read

### A1.1 Context

D1 admits a source that names nothing. An `EVAL` that reads a variable or calls a routine still
takes the full path, although it cannot declare or import anything either. Of the steps of that
path, ADR-22586 D5 already skips the ones that exist for declarations (#25595). What is left is
the RakuAST finalize, the snapshots of the caller's routines, types and documentation, and their
restore.

A prototype (branch `proto/23291-reads-lane`) lets such units into the lane. µs per `EVAL`,
profiling build, two alternating runs of 4,000:

| source | full path | prototype | Raku++ 5.12 | rakudo |
|---|---:|---:|---:|---:|
| `$x+N` | 93, 97 | 45, 45 | 6.0 | 2,573 |
| `@a[1]+N` | 92, 91 | 40, 40 | 6.7 | 3,301 |
| `[1,2,N].sum` | 118, 123 | 54, 54 | 7.8 | 3,319 |
| `idn(3)+N` (a user's sub) | 169, 177 | 100, 106 | 8.4 | 2,957 |
| `my $y = N; $y` (not admitted) | 227, 227 | 232, 227 | 9.0 | 2,837 |
| `5+N` (in the lane today) | 12.4, 12.5 | 12.9, 12.7 | 5.3 | 2,442 |

mutsu is the profiling build here and PGO builds are faster, so the columns of mutsu compare with
each other, not exactly with Raku++. The gap to Raku++ stays large either way: this amendment is
about cost that has no purpose, not about winning a benchmark. No program of Anton's suite is known
to get faster from it.

### A1.2 Decision

**A1. Admission.** A string `EVAL` that D1 does not take is parsed as today. The lane then takes
the unit when all of these hold:

- the source spells no compile-time code (`source_may_read_compunit`) and holds no block, statement
  separator, comment or pod;
- the unit only reads variables and calls routines and methods (`declares_nothing`);
- the checks that judge such a unit pass: undeclared variables, attributes and routines,
  placeholders, and the operator arguments (`check_eval_reads`, `check_eval_static_refutations`);
- it calls neither `EVAL` nor `EVALFILE`, and none of the arguments D1 excludes is given.

Otherwise the full path continues **with the statements already parsed**. The prototype parses a
second time, which `t/rakuast/rakuast-ast-literal-marker.t` caught.

**A2. RakuAST.** The maintainer's condition in D2 stays: a tree somebody can see is always built.
The unit's own tree is visible only to code that runs while the unit compiles, and a unit that A1
admits runs none. Debug builds still finalize every such unit through RakuAST and assert that the
lowered statements equal the ones the lane compiles.

**A3. Frames and errors.** A unit that only reads can still run user code (a called sub, a `Proxy`,
an overridden operator), so it always runs inside the frames of D3 and is never run a second time:
an exception is the lane's own.

**A4. What the caller hides stays hidden.** A callee's `EVAL` must not see the `my sub` of its
dynamic caller. The lane keeps that step of the full path (`hide_dynamic_callers_local_subs`).

**A5. The compiler.** The lane uses the construction of the full path. Sharing the compiler of D4
would need the names of the scope to be seeded again for each unit; it can follow if it pays.

### A1.3 Checks

- The prototype ran the 4,617 files of `t/` that use `EVAL`, or a `Test` function that does, on a
  debug build with the assertion of A2 on. 4,614 pass. The three others fail for the reasons that
  A1 (the parse happens once; a nested `EVAL` keeps its own unit name) and A4 answer.
- The implementation adds tests that rakudo confirms for each of these: `CALLER::`, `callframe` and
  the backtrace seen from a called sub, an exception thrown by one, a `Proxy` read, a slang active in
  the caller, and a caller's `my sub`.

### A1.4 Consequences

- `EVAL` of a short expression over variables costs about half, with a user's sub about 40% less.
- Memory: the lane keeps less than the full path, see A1.5. The 2-4 MB more that the first measurement
  showed are not kept by the lane.
- The set of units that skip steps grows from "names nothing" to "reads only". The risk is the one of
  D1: a skipped step that mattered. It is larger here, because these units reach user code and the
  caller's scope, and the three failures show it is real. A1.6 is how such a step is noticed.
- A step added later to the full path must state whether a unit that only reads needs it.

### A1.5 Memory

The first measurement of this amendment compared the peak (`VmHWM`) of three runs each and found
103-106 MB for the full path and 107-108 MB for the prototype. Counted again on a debug build, with
the same binary and a switch that turns the lane off, every source evaluated once:

| bytes the allocator holds at exit, `$x+N` | 100 `EVAL`s | 4,000 | 12,000 | per `EVAL` |
|---|---:|---:|---:|---:|
| full path | 1,752,520 | 2,536,400 | 4,043,136 | ~190 |
| prototype | 1,504,848 | 1,998,400 | 2,855,192 | ~110 |

`idn(3)+N` gives the same picture. In `VmRSS`, three alternating runs of 7,500 `EVAL`s:

- **Heap and stacks** (`RssAnon`): 45.2-45.3 MB for the full path, 43.7-43.8 MB for the prototype.
- **Pages of the binary** (`RssFile`): 84-88 MB for both. They differ by up to 4 MB between two runs
  of the *same* configuration, before the first `EVAL` too.
- **The peak** is reached before the loop's first 2,500 `EVAL`s end and does not move afterwards.

So the likely source of the 2-4 MB is how many pages of the binary were resident, which varies by that
much from run to run; the new counts show no extra memory of the lane. The first measurement was not
repeated on its own profiling build.

**Growth.** Memory does grow with the number of *different* sources, on both paths, and the lane
grows more slowly. This amendment does not add to it, so it brings no limit of its own. What the
~110 bytes are has not been traced. The implementation records the same table for its build and does
not go in if the lane holds more per `EVAL` than the full path.

### A1.6 Noticing a skipped step that mattered

Three checks, each for a kind of mistake the others miss:

1. **Debug builds audit the restore.** The full path takes snapshots (routine registry, types,
   callable ids, the caller's environment) and puts them back after the unit. In a debug build the
   lane takes the same snapshots, does *not* restore, and asserts after the run that a restore would
   have changed nothing. A difference is by definition a step that mattered, and the message names
   the table and the key. Every admitted `EVAL` in `cargo test`, `t/` and roast checks this, as with
   the tree of A2.
2. **The same source through both paths.** `MUTSU_EVAL_LANE=off` sends every `EVAL` down the full
   path. A test runs a list of sources, each in two processes, one per setting, and compares the
   value, the output, the exception (type, message, backtrace) and what the caller sees
   afterwards: its variables, `$_`, `$!`, `$/`, routines, types and the next `EVAL_<N>` name. Two
   processes, because running a unit twice in one would repeat its side effects. The list holds the
   cases of A1.3 and a generated part that combines each kind of read with each kind of caller
   (routine, method, block, `my sub`, slang, another `EVAL`). This finds what the first check cannot
   see: a missing preparation *before* the run.
3. **The nightly run** executes the files of `t/` that use `EVAL` with the lane on and with
   `MUTSU_EVAL_LANE=off`, and reports a file whose result differs. The pull request that brings the
   lane does this once over `t/` and roast before it is merged.

The checks are themselves checked: the implementation removes the answers to the prototype's three
failures (A1 and A4) one at a time and confirms that at least one check reports each.

`MUTSU_EVAL_LANE=off` stays available in released builds, so a user who suspects the lane can rule
it out, like `MUTSU_SPEC_TIER=off`. It is read once per process.

### A1.7 Implementation notes (2026-12-31)

- The lane starts inside `builtin_eval_in`, after the unit's name, package and frames are in place, so
  it shares those with the full path. It leaves out `with_eval_import_scope` too: a unit
  that only reads imports nothing.
- It also declines a unit that asks for a prelude (`inject_unit_preludes`), which declares.
- **Memory**, bytes the allocator holds at exit, debug build, every source evaluated once:

  | `$x+N` | 100 `EVAL`s | 4,000 | 12,000 | per `EVAL` |
  |---|---:|---:|---:|---:|
  | full path | 1,800,952 | 2,562,664 | 4,006,808 | ~190 |
  | lane | 1,799,912 | 2,117,640 | 2,900,928 | ~90 |

  `idn(3)+N` gives ~190 and ~90 as well. A first version that kept the import scope held as much as the
  full path, because each scope interns a name.
- **The checks of A1.6.** The 4,763 files of `t/` and the 654 of the roast whitelist that use `EVAL` (or a
  `Test` function that does) pass on a debug build with the lane and the audit on.
- **Taking the three answers away.** Without A4 two tests fail. Parsing a declined source twice, and
  admitting a nested `EVAL`, no longer change any result that a test sees: the prototype differed there because
  it parsed and named the unit outside the frames of the full path. Both conditions stay, the first
  because a second parse is wasted, the second because the nested unit is the one that may declare.

### A1.8 Alternatives considered

- **Leave it.** Reasonable if `EVAL` in a loop is not worth the risk above: one `EVAL` is already
  15 to 35 times faster than rakudo's here.
- **Make the finalize cheaper.** It helps every unit, and it is 23-26k of the 232-343k instructions of
  such an `EVAL`; the snapshots would stay.
- **Admit `my` too.** Its declaration has to be kept out of the caller, which is what the snapshots
  are for. Not proposed.
