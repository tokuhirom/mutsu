# ADR-21236: A scope variable with a static cell takes the cell's value when it is first touched

- **Status**: Accepted (2026-12-13, option A, D4 kept as a clone and recorded as a rakudo divergence; maintainer decision in the project thread); amendment 1 Accepted; amendment 2 Accepted (2026-12-13)
- **Issue**: [#21236](https://github.com/tokuhirom/mutsu/issues/21236)
- **Related**: [ADR-20690](20690-inner-scope-static-pad.md) (a BEGIN-time closure captures the
  static container; option A), [ADR-0134](0134-begin-time-prologue.md) (static cells for the inner
  lexicals a lifted `BEGIN` reaches), [ADR-20166](20166-parse-time-unit-pad.md) (the parse-time
  unit pad), [ADR-20492](20492-a-custom-scalar-descriptor-hooks-the-store.md) §5.3-5.4 (a cell's custom
  descriptor), #10333 (an `@`/`%` head binds its cell), #21607 (an `@`/`%` with a user trait
  clones its cell), carrier [#20166](https://github.com/tokuhirom/mutsu/issues/20166)

## 1. Context

ADR-20690 made a closure that a nested `BEGIN` creates capture the scope's **static cell**, the
container that stands for rakudo's compile-time pad entry. Each entry of the scope then starts its
own variable from the cell, in the scope's **head**, which the prologue lift writes in place of the
declaration (`Walker::cell_access`, `src/runtime/begin_prologue/nested.rs`):

- a scalar: `decl_from_cell(.., bind = false)`, `my $w = $cell` (a value copy), followed by the
  `CloneDescriptor` trait (ADR-20492 §5.4);
- an `@`/`%` with no trait: `decl_from_cell(.., bind = true)`, `my @w := @cell` (#10333);
- an `@`/`%` with only user traits: `clone_decl_from_cell`, `my @w := @cell.clone` (#21607);
- any declaration with a built-in trait (`is default`): the copy, as for a scalar.

`decl_from_cell` marks the head `begin_static = true` and sets `has_initializer = !bind`, so after
the transform a copying head looks like a declaration with an initializer.

The head runs **when the scope is entered**. rakudo copies the static value later, **when the
variable is first touched**: MoarVM marks such a lexical's static value "clone on access" and the
frame vivifies the slot from it the first time anything reads, writes, binds or takes a reference
to it. The difference shows only when a BEGIN-time closure writes the cell after the scope is
entered and before the variable's first touch.

Measured on rakudo 2026.11 and on mutsu `main` at 14efe303. Each row runs as
`my $c; { ROW }` (with `use MONKEY-SEE-NO-EVAL` for S). In every row the `BEGIN` runs at parse time
(`run_parse_time_begin` returns `Ran`) and the prologue lift then writes the head above.

| # | Row | rakudo | mutsu |
|---|---|---|---|
| A | `my $w; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `(Any)` |
| B | `my $w; BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w` | `(Any) (Any)` | `(Any) (Any)` |
| C | `for 1..2 { my $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w }` | `1 2` | `(Any) 1` |
| C2 | `for 1..3 { my $w; BEGIN { $c = { $w = ($w // 0) + 5 } }; print $w.raku; $c(); say $w.raku }` | `Any Any / 5 5 / 10 10` | same |
| D | `my @w; BEGIN { $c = { @w.push(5) } }; $c(); say @w` | `[5]` | `[]` |
| D1 | `my @w; BEGIN { $c = { @w.push(5) } }; say $c(); say @w` | `[5] [5]` | `[5] []` |
| D2 | `my @w; BEGIN { $c = { @w.push(5) } }; say @w; $c(); say @w` | `[] []` | `[] []` |
| D3 | `my %h; BEGIN { $c = { %h<a> = 1 } }; $c(); say %h` | `{a => 1}` | `{a => 1}` |
| D4 | `for 1..3 { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); @w.push(1); say @w.raku }` | `[] [1] / [5] [5,5,1] / [5,5,1] [5,5,1,5,1]` | `[] [1] / [1] [1,1] / [1,1] [1,1,1]` |
| E | `my Int $w; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `(Int)` |
| F | `my $w is default(3); BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `5` |
| F2 | `my $w is default(3); BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w` | `3 3` | `3 5` |
| G | `my $w; BEGIN { $c = { $w = 5 } }; my $r := $w; $c(); say $r` | `(Any)` | `(Any)` |
| I | `my $w; BEGIN { $c = { $w } }; $w = 3; say $c()` | `(Any)` | `(Any)` |
| J | `my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w }; $c(); say $f()` | `5` | `(Any)` |
| K | `my Int:D $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `1` | `1` |
| L | `my ($a, $b); BEGIN { $c = { $a = 5; $b = 6 } }; $c(); say "$a $b"` | `5 6` | `5 6` |
| M | `for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w }` | `(Any) (Any)` | `1 2` |
| N | `my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w = 7 }; $f(); say $c(); say $w` | `5 7` | `5 7` |
| O | `my $w; BEGIN { $c = { $w = 5 } }; sub r($x is rw) { $x = 8 }; r($w); $c(); say $w` | `8` | `8` |
| P | `my $w; BEGIN { $c = { $w = 5 } }; my $f = { { $w }() }; $c(); say $f()` | `5` | `(Any)` |
| Q | `my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w := 9 }; $c(); $f(); say $w` | `9` | `9` |
| R | `my $w; BEGIN { $c = { $w = 5 } }; $c(); say MY::<$w>` | `5` | `(Any)` |
| S | `my $w; BEGIN { $c = { $w = 5 } }; $c(); say EVAL q[$w]` | `5` | `(Any)` |
| T | `my $w is marked; BEGIN { $c = { $w = 5 } }; $c(); say $w` (user trait) | `5` | `(Any)` |
| T2 | as T, with `say $w;` before `$c()` | `(Any) (Any)` | `(Any) (Any)` |
| U | `my @w is default(1); BEGIN { $c = { @w.push(5) } }; $c(); say @w` | `[5]` | `[5]` |
| V | `my $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `1` | `1` |

(`my Int:D $w;` with no initializer is a compile error on both, so a `:D` declaration always has an
initializer.)

What the rakudo column pins:

1. **Any touch vivifies.** A read (B, D2, T2), a write (N), a bind (G), an `is rw` argument (O)
   each give the entry its own container, copied from the cell at that moment. After it, the
   closure's writes to the cell no longer reach the variable.
2. **Entry alone does not.** A closure call between entry and first touch is seen (A, C, D, E, T).
3. **A closure made at run time is no touch.** J's and P's `$f` capture the frame and read `$w`
   only when called, after `$c()`: the read vivifies then and sees `5`, at any closure depth.
4. **It applies to `@` and `%`** (D, D1, D3, U), to a typed scalar (E), to each element of a
   grouped declaration (L), and to the introspection paths (`MY::`, R; `EVAL`, S).
5. **Only an initializer touches at the declaration** (K, V). A trait does not, built-in (F, F2)
   or user (T, T2): F2 reads `3`, the default, and keeps it after the closure's write.
6. **`state` is not lazy** (M): the state variable is set up when its block's closure is cloned,
   before the body runs, and never sees the BEGIN-time closure's writes.

What mutsu `main` does instead, from the same rows:

- A **scalar** head copies the cell at entry (A, C, E, J, P, R, S wrong). The BEGIN-time closure's
  container *is* the scalar cell: C2 matches, since each entry copies what the previous
  iteration's closure call left.
- An **`@`/`%`** head binds the prologue's cell (#10333), but that cell is **not** the Array the
  BEGIN-time closure holds: D1's `$c()` returns `[5]` while `@w` stays `[]`, and D4's entries keep
  the entry's own pushes (`[1]`, `[1,1]`) and never the closure's. The parse-time run's container
  and the prologue cell are two objects here; the cell got a copy of the parse-time value when the
  replay handed it back (ADR-17558 §7.17). So ADR-20690's "the unit adopts the cells" does not hold
  for an `@`/`%` that a parse-time BEGIN's closure keeps.
- A declaration with a built-in trait keeps the cell live after a read (F2's second `5`).
- `state` has no cell: its BEGIN stays in place and the closure captures the live state variable
  (M; see "`state`" in §2).

The rows that already match (B, D2, D3, G, I, K, L, N, O, Q, U, V) are kept as regression rows.

The shape is rare (it needs a BEGIN-time closure that writes a scope variable, called before the
scope reads that variable), so the cost of the fix must stay with the variables that have a
static cell.

## 2. Options

### Option A: a per-variable lazy slot, only for variables with a static cell (recommended)

For a scope variable that has a static cell and **no initializer** (traits allowed, `state`
excluded), the scope's head does not copy or bind the cell. It stores a **vivify marker** in the
slot that names the cell. Every access the compiler emits for that variable goes through one
checked op, `VivifyLocal`, before the ordinary access: if the slot holds the marker, it makes the
entry's container from the cell's current state, stores it in the slot and goes on.

**What vivifying makes.** One rule for every sigil: a fresh container holding a copy of the cell's
current state.

- `$`: a fresh Scalar holding the cell's value, with the cell's descriptor (declared type,
  `is default`, a custom descriptor; ADR-20492 §5.4's `CloneDescriptor`, now run at vivify).
- `@`/`%`: `@cell.clone` / `%cell.clone`, keeping the aggregate's type, `is default` and any role a
  BEGIN-time user trait mixed in. This is what `clone_decl_from_cell` (#21607) does today for the
  user-trait case; it becomes the rule for every `@`/`%` with a cell.

This **replaces** ADR-20690 §2 option A's entry rule ("a value copy for `$`, the bound object for
`@`/`%` (#10333)") for the variables it covers, and with it the `bind = true` head of
`decl_from_cell` for those variables. The bind gave the right answer for D only if the cell were
the closure's Array, which it is not (D1); the clone gives D, D1, D2, D3, U and D4's first entry.

**The cell is the closure's container.** The vivify copies from the container the BEGIN-time
closure writes. For an `@`/`%` that a parse-time BEGIN's closure keeps, the replay must bind the
cell to the parse-time container instead of copying its value into a second one (the D1 split
above). This is ADR-20690's adoption step, made to hold for `@`/`%` too.

**The marker condition.** The `static_decl` that `cell_access` holds is not the declaration as
written: `bind_decl` stored the static half that `phasers::split_var_decl` split off, and the
initializer, if any, is the separate `assign` beside it (`BindingKind::Local { static_decl,
assign, .. }`). A split-off half always has `has_initializer: false`, and a `:D` declaration with
an initializer comes back as `has_initializer: false` with `begin_static_definite: true` (its
static state is the nominal type object). So the condition is read from the binding, before
`decl_from_cell` rewrites anything: **`assign.is_none() && !marks.begin_static_definite`** on the
static half, and the static half's `bind` is `None`. `my $w = 1` (V) has an `assign`;
`my Int:D $w = 1` (K) has both an `assign` and `begin_static_definite`; neither is lazy. `state`
never reaches `cell_access` (below). When the condition holds, it asks for the lazy head:
`decl_from_cell` sets a new `VarMarks::begin_static_lazy` flag (alongside `begin_static`) and
leaves `expr` as the marker load, not `$cell`. The compiler keys the checked op on
`begin_static_lazy`, never on `has_initializer`, which `decl_from_cell` overwrites. A grouped
declaration (L) is split by the parser into one `VarDecl` per element, so each element gets its own
marker.

`begin_static_definite` (a `:D` declaration's head falls back to its initializer while the cell
holds a type object) only exists on a declaration with an initializer, since a `:D` one without an
initializer is a compile error. The condition above excludes it, so lazy declarations never carry
it, and its handling stays as is (row K).

**User traits (T, T2).** `split_var_decl` returns `None` for a declaration with a user trait, so
such a declaration reaches `bind_decl` only through `Walker::lift_var_traits`
(`begin_prologue/nested/var_traits.rs`): it strips the user traits, binds the stripped declaration
(which then splits like a plain one), sets `lifted_traits` and lifts the trait application as a
BEGIN over the cell. The marker condition applies to that stripped declaration unchanged. The head
`cell_access` builds for it is `seeded_decl(name, head)`: `SeedStash`, the declaration,
`SeedRestore`, so that a value the scope's replayed ENTER queue stored through `Variable.var`
survives the declaration. With the lazy head:

- the declaration in the middle stores the marker instead of copying the cell;
- `SeedStash` is unchanged (it reads no slot);
- `SeedRestore` is a write to the variable when a value was seeded: it vivifies first (a fresh
  container from the cell, with the cell's custom descriptor, ADR-20492 §5.4), then stores the
  seeded value, so a seeded variable is touched at its declaration, as it is on rakudo by the ENTER
  phaser's write; with nothing seeded it leaves the marker;
- the scalar's `CloneDescriptor` step after the head moves into the vivify;
- in a role body (`in_role_body`, no seeding) the head is the lazy declaration alone;
- an `@`/`%` with only user traits takes the lazy clone, which is what `clone_decl_from_cell` does
  today at entry (#21607).

**`state` (M).** `bind_decl` gives a `state` declaration `BindingKind::Opaque`
(`begin_prologue/nested.rs`, the `if !*is_state` guard), so it never gets a cell. On M the
parse-time loader refuses the BEGIN ("it reaches the variable w, which is not the unit's"), the
prologue lift cannot lift it past an `Opaque` binding, and the BEGIN stays in place in the loop
body: it runs on the block's first entry and its closure captures the run-time frame's state
variable itself. That is why M counts `1 2`. The fix gives `state` a cell too: `bind_decl` makes a
`state` declaration a `Local` binding, so the BEGIN lifts and its closure captures the cell, and
the head becomes `state $w = $cell`-style eager initialization, which the existing `state` once-
per-clone rule runs when the block's closure is cloned (before the body, so before the closure
call). The `state` head is never lazy. A `state` with an initializer keeps its initializer, run
once per clone as today.

**Which accesses are checked.** Every access to the slot in the declaring scope and every
outer-slot access to it from a closure at any depth: reads, writes, binds (`:=` either side,
Q), `.VAR`, a reference taken by `\` or by passing the variable to an `is rw` / `is raw` parameter
(O), and a run-time closure's access through its outer slot (J, N, P). A closure's *creation* is no
access (fact 3).

- Only variables with `begin_static_lazy` get the marker and the checked op. Every other variable
  compiles as today.
- A declaration with an initializer keeps today's copying head: it touches the variable at the
  declaration (fact 5).
- `state` gets a cell and an eager copy at its block's clone, and its BEGIN no longer stays in
  place (fact 6, row M).
- The parse-time path and the prologue path share the head, so the change is one place for the
  head (`decl_from_cell`) and one compiler rule for the accesses.

Pros: matches every measured row. No cost outside the rare variables. Keeps ADR-20690 option A's
model (the cell is the static pad's container); only the moment and the kind of the entry copy
change.

Cons: a new value state (the marker) that must never escape the slot (see "Escape paths" in §5).
The checked op adds a branch to each access of those variables. The `@`/`%` entry becomes a
clone per touch instead of a bind.

### Option B: lazy static values for every lexical, as MoarVM does

Give every frame a static-value table and a per-slot "clone on access" flag, and vivify any
flagged slot on first access, for all lexicals.

Pros: the general rakudo model. Other rakudo behaviours that depend on lazy vivification would
fall out of it.

Cons: a VM-wide change to slot access, frame creation and closure capture, with a cost on every
lexical access in every program, for a shape that only the static-cell variables can show. No
other measured mutsu divergence needs it today.

### Option C: bind the variable to the cell until its first write

The head binds `$w := $cell`; the first assignment rebinds the slot to a fresh container.

Rejected by the measurements: a read must vivify (B: rakudo's second read is `(Any)`, this gives
`5`), and so must a bind (G: `$r` would stay bound to the cell and see `5`). Making reads and
binds rebind too turns it into option A with a worse marker (a live container instead of an inert
one).

### Option D: keep the entry copy and record a divergence

Add A, C, D, D1, E, F2, J, M, P, R, S and T to `docs/rakudo-divergences.md`.

Pros: no work. Cons: twelve wrong answers kept on purpose, and the `@`/`%` split (D1) is wrong in a
way no reading of rakudo explains.

## 3. Recommendation

**Option A.** It is the MoarVM rule restricted to the only variables where the rule is
observable, so its cost and its risk stay with them. Option B buys generality no measured case
needs, at a VM-wide cost. Options C and D leave measured cases wrong.

## 4. Consequences

- A scope variable with a static cell and no initializer is vivified at its first access in each
  entry, from the cell's state at that moment, whatever its traits. Entry itself copies nothing.
- An `@`/`%` with a static cell gets a clone of the cell at its first touch, not the cell itself.
  ADR-20690 §2's entry rule and #10333's bind are superseded for these variables; ADR-20690 gains
  a note pointing here.
- The cell an `@`/`%` vivifies from is the container the BEGIN-time closure writes.
- `state` gets a static cell and copies it at its block's clone; the closure no longer reaches the
  live state variable.
- The vivify marker is a new slot state, confined to the compiled frame: anything that hands out a
  slot's value or container vivifies first.

## 5. Implementation plan

1. **One cell per `@`/`%`.** Make the replay of a parse-time BEGIN bind an `@`/`%` scope cell to the
   parse-time container (D1: `$c()` and `@w` see one Array before any lazy change). Test rows D1
   and D4 under today's entry rule first, then under the lazy one.
2. **The marker and the op.** `VarMarks::begin_static_lazy`, a marker value that holds the cell,
   and a `VivifyLocal` check (an opcode, or a flag on the local load/store/bind ops for the slots
   that need it). Unit tests: a marker slot vivifies once per entry, a vivified slot is untouched,
   a loop entry re-marks the slot (C, C2, D4).
3. **The head and the compiler rule.** `cell_access` picks the lazy head by the condition in §2;
   the compiler emits the check before each access of a `begin_static_lazy` variable, including a
   closure's outer-slot access at any depth. The scalar `CloneDescriptor` and the user-trait
   seeding's restore vivifies (§2, "User traits"). `state` gets a `Local` binding and the eager
   copy. Add `begin_static_lazy` wherever the marks are tested for a plain declaration:
   `VarMarks::is_plain` (`src/ast/var_marks.rs`), the `plain_marks` list in
   `src/parser/stmt/simple/begin_at_parse.rs`, and the `begin_static*` checks in
   `src/compiler/helpers_ast_utils.rs`, so a lazy declaration is never taken for a plain one. Main
   test
   `t/control/begin-closure-lazy-static-vivify.t` with every row of §1 as an `is` check against the
   rakudo column, except D4's later entries (§6).
4. **Escape paths.** Each path that can see a raw slot vivifies first:
   - closure clone and capture (`&?BLOCK`, a closure taken before the first touch and called
     after): `t/control/begin-lazy-vivify-closure-clone.t`;
   - `EVAL` against the frame (S): `t/control/begin-lazy-vivify-eval.t`;
   - `MY::`, `OUTER::`, `CALLER::` pseudo-stashes (R): `t/control/begin-lazy-vivify-my-pseudo.t`;
   - `--dump` / debugger views of a frame show the marker as the unvivified value.

**A leaked marker.** The marker holds its cell, so any path that meets it can vivify. A path that
reaches it without the checked op is a bug: debug builds panic there, so the test suite finds a
missed path, and release builds vivify in place (make the container from the cell, store it in the
slot, go on), which gives the right answer instead of a stale default and never crashes.

Close condition for #21236: every row of §1 matches `raku`, and `docs/rakudo-divergences.md`
gains no entry for them, **except D4's later entries** if the maintainer keeps the clone (§6): then
the implementing PR adds that one divergence entry, with D4 as its repro.

## 6. Open questions

- **D4's later entries.** On rakudo, an `@` touched before the closure call is a clone on the
  loop's first entry (`[] [1]`) but the static Array itself on later entries (`[5] [5,5,1]`: the
  closure's push and the entry's push land in one Array). Option A as written clones on every
  entry and gives `[5] [5,1]` on the second. Matching rakudo needs a second rule (alias the cell
  once any entry has vivified it); keeping the clone is a rakudo divergence for
  `docs/rakudo-divergences.md`. The scalar case (C2) has no such split.
  **Decided (2026-12-13): keep the clone and record the divergence.** One rule for every entry is simpler
  and keeps each entry's `@` its own container, which is what the first entry and every scalar
  already do; the rakudo behaviour depends on whether an earlier entry vivified the slot, which no
  roast file or documentation specifies.

## Amendment (2026-12-13, Accepted): an `@`/`%` stays bound to its static cell on every entry

**Status of this amendment**: Accepted (2026-12-13, maintainer decision in the project thread). It replaces the
`@`/`%` part of option A. Scalars and `state` are unchanged.

### What changed

Implementing option A showed that its `@`/`%` rule (a clone of the cell at the first touch of
every entry) breaks behaviour mutsu already matches on rakudo, in a far more common shape than
the rows of §1. An `@`/`%` that a nested `BEGIN` touched is the **same object on every entry**
of its scope, as rakudo's pad clone hands every frame the static pad's own Array or Hash
(#10333):

```raku
sub arr { my @a; BEGIN @a.push(1); @a.push(2); @a.join(",") }
say arr(); say arr();
```

- raku: `1,2` then `1,2,2`.
- option A as written: `1,2` then `1,2` (each entry clones the cell).

`t/control/begin-nested-container-shared-static.t` (6 of 13 tests, including a loop body, a
closure body and an `INIT` phaser) and `t/control/begin-nested-typed-container.t` (1 test) pin
that sharing, and the clone-every-entry rule failed all 7.

D4 shows the same sharing from the other side: from the second entry on, rakudo's entry and the
BEGIN-time closure push into one Array. rakudo clones only on the **first** entry, and only when
all of these hold: a BEGIN-time closure captured the variable, the `BEGIN` itself did not touch
the variable, and the entry touches the variable before that closure runs (rows D2 and D4's
first iteration). The first entry's own writes then go into the clone, so the static Array the
later entries share holds only the closure's pushes. Measured on raku 2026.11 (`my $c;` ahead of
each):

| Code | raku |
|---|---|
| `{ my @w; BEGIN { $c = { @w.push(5) } }; say @w; $c(); say @w }` | `[] / []` |
| `for 1..3 { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); @w.push(1); say @w.raku }` | `[][1] / [5][5, 5, 1] / [5, 5, 1][5, 5, 1, 5, 1]` |
| `sub f { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku }; f() for 1..3` | `[][] / [5][5, 5] / [5, 5][5, 5, 5]` |
| `for 1..3 { my @w; BEGIN { @w.push(0); $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku }` | `[0][0, 5] / [0, 5][0, 5, 5] / [0, 5, 5][0, 5, 5, 5]` |

The last row, where the `BEGIN` touches `@w` itself, shares from the first entry.

### Decision

- An `@`/`%` with a static cell keeps today's head on every entry: `my @w := @cell` (#10333), or
  `my @w := @cell.clone` for one with only user traits (#21607). No refresh, no flag.
- The cell is the container the BEGIN-time closure holds. A parse-time `BEGIN`'s replay that
  rebinds the name (`@w := <container>`) binds the cell back to that container (the lifted body's
  copy-out binds instead of assigning), so the closure and every entry share one Array or Hash.
  This is §2's "the cell is the closure's container" step, kept.
- Rows D, D1, D3 and U match rakudo with this rule, and so does the table's last row (a `BEGIN`
  that touches the variable itself).
- What is left is the first entry when rakudo clones (the condition above), recorded as rakudo
  divergence C23 in `docs/rakudo-divergences.md`. On mutsu that entry shares the static
  container, so it sees the closure's pushes, and its own writes stay in the static container
  for every later entry. Measured on the implementation branch (fix/21236-lazy-static-vivify),
  for the table's first three rows: `[] / [5]`; `[][5, 1] / [5, 1][5, 1, 5, 1] / [5, 1, 5, 1][5,
  1, 5, 1, 5, 1]` (every iteration differs, through the first one's `push(1)`); `[][5] /
  [5][5, 5] / [5, 5][5, 5, 5]` (only the first call differs). This replaces §6's divergence for
  D4's later entries.
- The close condition of §5 becomes: every row of §1 except D2 and D4 matches `raku`, and C23
  records the first-entry clone.

### Alternatives

**Clone on the first entry only, as rakudo does.** Mark the cell "first entry pending" when the
`BEGIN` made a closure over the variable without touching it, have the first entry refresh the
variable with a clone at its first touch (the scalar flag mechanism) and clear the mark, and bind
every later entry. That reproduces every row above. It is not taken now because the prologue
cannot tell the two kinds of `BEGIN` apart: a parse-time `BEGIN` reaches the lift only as its
replay, which binds every variable it reached (`@w := <container>`), whether its body touched the
variable or only a closure did. The parse-time run would have to record, per variable, whether
the body touches it outside a closure, and carry that to the replay. That is follow-up work for
the remaining divergence ([#21798](https://github.com/tokuhirom/mutsu/issues/21798)), not a reason to keep clone-every-entry.

### Not covered here

Two scalar shapes stay wrong after the implementation and get their own issues: F2 (`is default`
takes the parse-time path whose replay binds the variable in place, so it never reaches the
lazy head) and an access in the same statement as the closure call (`say $c() + $w`), since the
refresh runs before the statement.

## Amendment 2 (2026-12-13, Accepted): an `@`/`%` binds its static cell at the first touch only once the cell has been stored into

**Status of this amendment**: Accepted (2026-12-13, maintainer decision in the project thread). It replaces the Decision of the first amendment for
`@`/`%`, and removes rakudo divergence C23 except for the narrow case under "Remaining
divergence". Scalars and `state` are unchanged.

### What changed

The first amendment described rakudo's behaviour as "clone on the first entry only, when a
BEGIN-time closure captured the variable and the entry touched it first", and deferred it to
#21798 because the prologue could not tell a `BEGIN` that touched the variable from one that only
made a closure over it. Measuring more shapes on raku 2026.11 shows that the rule is neither
about the *first* entry nor about the closure. It is about whether the **static container has
been stored into** when an entry first touches the variable (`my $c;` ahead of each row):

| # | Code | raku |
|---|---|---|
| R1 | `sub f { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; @w.push(1); say @w.raku }; f(); f(); $c(); f(); f()` | `[][1] / [][1] / [5][5, 1] / [5, 1][5, 1, 1]` |
| R2 | `sub f { my @w; BEGIN { $c = { @w.push(5) } }; $c(); print @w.raku; $c(); say @w.raku }; f() for 1..3` | `[5][5, 5] / [5, 5, 5][5, 5, 5, 5] / ...` |
| R3 | `sub f { my @w; BEGIN { $c = { @w } }; print @w.raku; @w.push(1); say @w.raku }; f(); $c(); f(); f()` | `[][1] / [][1] / [][1]` |
| R4 | `sub f { my @w; BEGIN { @w.elems }; @w.push(2); say @w.raku }; f() for 1..3` | `[2] / [2] / [2]` |
| R5 | `sub f { my @w; BEGIN { @w.push(1); @w.shift }; @w.push(2); say @w.raku }; f() for 1..3` | `[2] / [2, 2] / [2, 2, 2]` |
| R6 | `sub f { my @w; my $g = { @w.push(2) }; BEGIN { $c = { @w.push(5) } }; $g(); $c(); say @w.raku }; f() for 1..3` | `[2] / [5, 2, 5] / [5, 2, 5, 2, 5]` |
| R7 | `sub f { my %w; BEGIN { %w<a> = 1; %w<a>:delete }; %w{rand} = 1; say %w.elems }; f() for 1..3` | `1 / 2 / 3` |
| R8 | `my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w = (9,); $d() }; f() for 1..2` | `[5] / [5, 5]` |
| R9 | `my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w[0] = 7; $d() }; f() for 1..2` | `[7] / [7, 5]` |
| R10 | `sub f { my @w; BEGIN { @w = 1..* }; say @w[^3] }; f() for 1..3` | `(1 2 3) / (1 2 3) / (1 2 3)` |

- R1: two entries before the closure ever runs each get their own Array, so it is not the first
  entry that is special. Once the closure has pushed, every later entry shares.
- R2: the closure pushes before the first entry's first touch, so the first entry shares too.
- R3 and R4: a closure or a `BEGIN` that only *reads* the variable never starts the sharing.
- R5 and R7: a store followed by a removal still starts it, even though the container is empty
  again.
- R8 and R9: a whole assignment (`STORE`) ends the sharing for that entry: its Array gets new
  storage, and the static container and the closure keep theirs. A store into an element, like
  `push`, goes into the shared storage.
- R10: a lazy list assigned at BEGIN time is shared without being reified.

This is what an entry's shallow clone of the static container gives in rakudo. The clone is a
new `Array` (or `Hash`) object, but it shares the static object's element storage once that
storage exists, and the storage is only created by the first store. A whole assignment gives the
assigned object new storage. #10333's sharing
(`my @a; BEGIN @a.push(1)`) is the same effect, so one rule covers both. The `BEGIN` body
and a closure the `BEGIN` made are not distinguished at all. That is why the parse-time run does
not need to record anything per variable, which was the obstacle the first amendment named.

### Decision

- An `@`/`%` with a static cell, no initializer, no trait and not `state` gets the lazy head of
  §2 that scalars already have. The head declares the variable as a **fresh** container of its
  declared type (not bound to the cell) and declares the flag `__begin_vivified_N`.
- Its refresh runs at the first touch, at the same places as a scalar's (before the statement, or
  inside run-time closures and interpolation blocks). The refresh binds the variable to the cell
  when the cell holds an element, and otherwise leaves the fresh container in place:
  `unless FLAG { @w := @cell if @cell.is-lazy || ?@cell; FLAG = True }` (`%` alike). The check
  never reifies a lazy list: a lazy cell counts as holding elements (R10), and `?` on an Array
  reifies at most one element of an eager one. `.elems` is not used, since it dies or never
  returns on an infinite list. An entry that binds shares the cell from then on, so its stores
  into elements go into the cell, where later entries and the BEGIN-time closure see them, as
  in rakudo (R1's last two calls, R6, R9).
- A whole assignment to such a variable (`@w = RHS`, also as an expression, as the expansion of
  `@w .= meth`, and as a target of a list assignment `($x, @w) = RHS`) detaches it first when it
  still shares the cell:
  `if @w =:= @cell { my @t := @cell.WHAT.new; @t = RHS; @w := @t } else { @w = RHS }`. The
  right-hand side is evaluated before the rebind, so `@w = @w.map(...)` still reads the shared
  elements. The fresh container has the cell's type (`Array[Int]` for `my Int @w`). The static
  container and the closure keep what they held (R8). Element stores (`push`, `splice`,
  `@w[0] = ...`) are not rewritten and keep sharing. A list assignment evaluates its right-hand
  side into a temporary first (`my $t := (RHS)`), then rebinds the variable to a fresh container
  of the cell's type and assigns `$t<>` to the target list.
- The cell stays the closure's container, and a parse-time `BEGIN`'s replay still binds the cell
  back to the container its closure captured (first amendment, kept). The refresh reads the cell
  at run time, so it sees the stores of a closure built at parse time as well as one built by the
  prologue. Neither path needs instrumenting.
- An `@`/`%` with only user traits keeps its per-entry `.clone` head (#21607), and one with
  `is default` keeps its whole declaration (#21771). Neither is in this amendment.
- Rows D, D1, D2, D3, D4 and U of §1, the table of the first amendment, and R1–R4 and R6 above all
  match rakudo under this rule, and so do `t/control/begin-nested-container-shared-static.t` and
  `t/control/begin-nested-typed-container.t`. C23 in `docs/rakudo-divergences.md` is replaced by
  the remaining divergence below.

### Remaining divergence

mutsu decides by "the cell holds an element now", while rakudo decides by "the static container
has ever been stored into". The two differ only when every stored element has been removed again
before an entry's first touch (R5, R7). There rakudo shares and mutsu gives the entry a fresh
container. A whole assignment matches rakudo either way, since it detaches in both. A direct
`@w.STORE(...)` call also detaches in rakudo but is not rewritten: on mutsu it stores into the
shared cell. Both cases go into C23. mutsu `Array`/`Hash` values carry no record of a past store, and adding one to every
container for this case is not worth its cost. C23 is rewritten to describe that case only.

### Alternatives

**Track "stored into" exactly.** A flag on the cell that every store sets would also match R5 and
R7. The stores come from the `BEGIN` body, from closures it made, and from entries that already
share the cell, and they include ones run by a closure the parse-time loader built and ran before
the prologue exists. Setting the flag would need either a bit on the container value itself,
written by every mutating Array/Hash operation, or instrumenting closures the parse-time loader
compiles. Both are large changes for two rows nobody relies on.

**Keep the first amendment's rule (bind on every entry) and C23.** That is what mutsu does today.
It gets R1's first two calls and R3/R4 wrong as well as D2 and D4, and the rule above is no
harder to implement than the scalar head mutsu already has.

### Implementation notes

- `nested/lazy_vivify.rs`: `is_lazy` accepts `@`/`%` names under the conditions above, and
  `refresh` builds the bind form for an aggregate. A `detach_assignments` pass (a `VisitMut` that
  stops at a same-name declaration, like the refresh inserter) rewrites whole assignments before
  the refreshes are inserted. `ReadRewriter` does not rewrite aggregate reads, so an aggregate statement keeps the
  refresh before the statement. An `@`/`%` used as a value operand is rare, and a read-in-place
  form would have to give back the container.
- `nested.rs` `cell_access`: a lazy `@`/`%` head is `decl_from_cell` with `bind: false` and an
  empty initializer (the declared type's fresh container), plus the flag. The lifted body keeps
  binding the cell, and copy-out keeps binding back.
- Tests: the rows above (R10 included), the first amendment's table, and the R8 shapes for `%`
  and for `.=`, in a new `t/routines/closure` file.
  The two `t/control` files above must keep passing.
