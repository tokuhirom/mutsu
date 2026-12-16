# ADR-20166: A parse-time unit pad: the program's top-level lexicals and routines exist while it parses

- **Status**: Accepted (maintainer decision, 2026-12-04, on #20227)
- **Issue**: [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-17558 (§7.1, §7.12, §7.15 to §7.17, §7.20), ADR-0134 (§2.2, §2.4),
  ADR-16595 (captured cells), ADR-12529 (frames and the static link)

## 1. Context

rakudo runs a `BEGIN` as soon as the parser reaches its end. mutsu parses the whole unit first and
runs its BEGIN-time effects in a prologue (ADR-0134). ADR-17558 slices 5a and 5b move a top-level
`BEGIN` of the program from the prologue to the parse, whenever running it there cannot be told
apart from rakudo's run:

- §7.12: a closed `BEGIN`;
- §7.15: one that reads dynamic variables;
- §7.16: one that calls an imported routine;
- §7.17: one over the unit's plain variables, run against **parse-time copies**, whose values a
  replay `BEGIN` writes back in the prologue.

A `BEGIN` that does not qualify stays in the prologue. §7.1's transitional rule then also keeps every
later compile-time effect there, a `use` included. §7.20 (Accepted) carves the slang `use` out of
that rule, at the cost of divergence C18. Four shapes remain, measured on #20166:

| `BEGIN` | Why it stays in the prologue |
| --- | --- |
| `my $s; BEGIN $s = $*REPO.Str;` | `$*REPO` is a compile-time dynamic (`COMPILE_TIME_DYNAMICS`) |
| `my $s; BEGIN $s = (1,2).map(*.Str);` | it makes a closure while it touches a unit variable |
| `my $s; BEGIN $s = (1,2).map({ .Str }).join(" ");` | the same |
| `sub g { 1 }; BEGIN g();` | the unit's own routine does not exist during the parse |

The last three come from one gap: **the unit's lexical scope does not exist while the parse runs.**
§7.17 works around it with copies. A copy is correct only while nothing keeps a reference to it,
which is why any closure refuses. The unit's routines have no parse-time existence at all.

## 2. Decision

### 2.1 The parse-time unit pad

While it parses the program, the loader keeps a **unit pad**: one container per top-level lexical
the parser has finished declaring, in the program interpreter, owned by the compile-time loader
subsystem (no new `Interpreter` field).

- A **variable** gets its container in its static state when the parser finishes its declaration.
  This is what rakudo's `BEGIN` sees: the type object for a typed scalar (`Any` untyped), an empty
  `Array` or `Hash` of its declared type or shape. Traits that apply at declaration (`is default`,
  `is dynamic`, a container type) are applied then.
- A **routine** (`sub`, `multi`, `proto` at the top level) is installed when the parser finishes it.
  Its free unit variables resolve to the pad's containers, and its calls to other unit routines
  resolve by name in the pad. This is the parse-time routine install that slang declarator actions
  already use (`install_parse_time_sub`), extended to ordinary routines.

A parse-time `BEGIN` binds its free unit names to the pad: no copy, and no replay.

### 2.2 The unit adopts the pad

When the unit compiles and runs, each top-level declaration that has a pad entry **adopts it**
instead of creating its own:

- A variable's slot is bound to the pad's container. Its run-time initializer assigns into that
  same container at its source position, as ADR-0134 §2.2 has the prologue's writes do today.
- A routine's registration adopts the parse-time routine object, so a closure a `BEGIN` made over
  it, or a `&g` it stored, is the routine the program calls. This is the shape #20183
  (`parse_composed_adoption.rs`, ADR-19959) gives a package composed at parse time.

Identity is therefore kept. A closure made at parse time over `$s` sees the program's later writes
to `$s`, because they are one container (ADR-16595's cell rule). This retires §7.17's copy-and-replay
and its "no closure" refusal.

### 2.3 `$*REPO` at parse time

A parse-time `BEGIN` sees as `$*REPO` the repository chain the parse's own module search uses.
§7.19 already applies a literal `use lib` to that search when the parser reaches it. A `use lib`
with a non-literal argument stays a prologue effect, as today, so no `BEGIN` after it runs at parse
time.

### 2.4 What stays in the prologue

Any shape the pad cannot model keeps its `BEGIN` in the prologue under §7.1. Each one is listed in
this ADR's issue with a repro, rather than left implicit:

- `our` variables and package-scoped routines (they live in a stash, not the unit pad);
- a declaration whose static state depends on a run-time value;
- the unit's own dynamic variable (§7.15).

**Amendment (maintainer decision, 2026-12-16, on #20166).** The original close condition was that
`t/` and the whitelisted roast have no top-level `BEGIN` left in the prologue. #20166 closed on the
program's measured shapes instead: every row of the issue's table, and a blockless `BEGIN` that
declares plain variables in its expression (#22364), run at parse time. A `MUTSU_TRACE=begin` sweep
of `t/` on 2026-12-16 still keeps 16 program-level `BEGIN`s. All of them are synthetic tests, and
each needs its own parse-time capability. They stay in the prologue as further exceptions:

- a grammar with tokens, or a lexical package the parse does not compose, named by the `BEGIN`;
- a package variable (`GLOBAL::d`, `C4::t`) or a `GLOBAL::<X> :=` binding;
- a symbolic lookup the run cannot model;
- a Test routine that `EVAL`s source text in the caller (`throws-like 'code', ...`);
- a body that declares `our` symbols or classes, a typed variable in an expression, or changes a
  type the parse did not compose;
- a stub routine reached through reflection, and a binding declaration's later variable.

`EVAL` and module units keep §3's rules. Their kept `BEGIN`s (22 and 10 in that sweep) are outside
this ADR. Divergence C18 and §7.1's rule stay for these exceptions. A case from a real program gets
its own issue.

### 2.5 Slices

1. `$*REPO` at parse time (§2.3).
2. A closure that captures no unit variable is not a reason to refuse: `{ .Str }` and `*.Str` read
   only their own parameters. This refines §7.17's `makes_closure` test to "makes a closure that
   captures a unit variable", and needs no pad.
3. The pad for variables, with the unit adopting it (§2.1, §2.2). This retires §7.17's copies.
4. The pad for routines (§2.1, §2.2).
5. Delete §7.1's transitional rule, §7.20 and C18.

Slices 1 and 2 are refinements of ADR-17558's own rules. Slices 3 to 5 are what this ADR decides.

## 3. Consequences

- **The program interpreter holds the unit's lexicals before the unit runs.** That is rakudo's
  model, where the compile-time pad is the run-time static pad.
- **Backtracking.** The parser memoizes and backtracks. A pad entry is created only from a
  **finished top-level statement** (the same point §7.12 hands a `BEGIN` to the loader), and no
  attempt is abandoned after that. An entry the unit does not adopt, which would be a bug, is
  dropped at the end of the parse.
- **Analysis never executes** (ADR-17558 §2.5, `docs/security.md`). The pad exists only on the
  program's parse in the running interpreter. `--dump-*`, `src/analysis/` and the LSP do not create
  one.
- **Modules, `EVAL` and `Str.AST`** keep today's rules. Each could later get its own pad the same
  way, but the measured cases are all in the program.
- **Precompilation** is unaffected: the program is not precompiled, and module units keep §7.12's
  rules.

## 4. Alternatives

- **Create the unit's real frame at the start of the parse** (ADR-0134 §2.4's interleaving). The
  frame's slot layout is decided by the compiler, after the parse. Building it early needs an
  incremental compile inside a memoizing, backtracking parser. The pad gives the same identity,
  because adoption binds the slots to the pad's containers, without an incremental compile. If
  interleaving ever lands, it absorbs the pad rather than conflicting with it.
- **Extend §7.17's copies to closures.** A closure keeps the copy, so the program's later writes do
  not reach it. This is wrong in exactly the cases it would admit.
- **Keep §7.1 and §7.20 for good.** That would leave C18 and a second order of module loads
  permanently. ADR-17558 already names this as the path to retire.

## 5. Open questions

- Does adoption need anything new for a `state` variable, or a typed container whose type is a
  class declared later in the unit? Today both make the `BEGIN` refuse. The ADR keeps them refused
  until a measured case needs them.

## 6. Declarative role composition slice (2026-12-06)

A top-level, non-parametric role with a purely declarative body composes when
the program parser closes it. A following `BEGIN` can inspect the role and its
methods before the rest of the unit parses. The unit retains the role's identity
and installs its own compiled method bodies, which capture the unit's lexical
scope. Role group candidates are matched by declaration site and role identity,
then restored to source order when the unit reaches the declaration.

`t/oo/role/begin-composes-role-at-parse-time.t` pins visibility before a later
syntax error, method captures, and role-group candidate separation. The role
suite also verifies candidate ordering and composition. Roles with
non-declarative bodies or parameter lists still follow the unit's existing
registration path. The remaining parse-time `BEGIN` refusals stay tracked on
[#20166](https://github.com/tokuhirom/mutsu/issues/20166).
