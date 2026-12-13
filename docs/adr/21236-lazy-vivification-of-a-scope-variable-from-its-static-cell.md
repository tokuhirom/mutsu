# ADR-21236: A scope variable with a static cell takes the cell's value when it is first touched

- **Status**: Proposed
- **Issue**: [#21236](https://github.com/tokuhirom/mutsu/issues/21236)
- **Related**: [ADR-20690](20690-inner-scope-static-pad.md) (a BEGIN-time closure captures the
  static container; option A), [ADR-0134](0134-begin-time-prologue.md) (static cells for the inner
  lexicals a lifted `BEGIN` reaches), [ADR-20166](20166-parse-time-unit-pad.md) (the parse-time
  unit pad), carrier [#20166](https://github.com/tokuhirom/mutsu/issues/20166)

## 1. Context

ADR-20690 made a closure that a nested `BEGIN` creates capture the scope's **static cell**, the
container that stands for rakudo's compile-time pad entry. Each entry of the scope then starts its
own variable from the cell: the scope's head is `my $w = $cell` (a value copy,
`decl_from_cell` in `src/runtime/begin_prologue/nested/cell_ast.rs`, marked `begin_static`), and
an `@`/`%` variable gets the same treatment.

That head runs **when the scope is entered**. rakudo copies the static value later, **when the
variable is first touched**: MoarVM marks such a lexical's static value "clone on access" and the
frame vivifies the slot from it the first time anything reads, writes, binds or takes a reference
to it. The difference shows only when a BEGIN-time closure writes the cell after the scope is
entered and before the variable's first touch.

Measured on rakudo 2026.11 and on mutsu `main` (`my $c` declared outside each block):

| # | Code (inside a block unless stated) | rakudo | mutsu |
|---|---|---|---|
| A | `my $w; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `(Any)` |
| B | `... BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w` | `(Any) (Any)` | `(Any) (Any)` |
| C | `for 1..2 { my $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w }` | `1 2` | `(Any) 1` |
| D | `my @w; BEGIN { $c = { @w.push(5) } }; $c(); say @w` | `[5]` | `[]` |
| E | `my Int $w; BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `(Int)` |
| F | `my $w is default(3); BEGIN { $c = { $w = 5 } }; $c(); say $w` | `5` | `5` |
| G | `my $w; BEGIN { $c = { $w = 5 } }; my $r := $w; $c(); say $r` | `(Any)` | `5` |
| H | `sub q { my $w; BEGIN { $c = { $w = 5 } }; $c(); $w }; q(), q()` | `5 5` | `5 5` |
| I | `my $w; BEGIN { $c = { $w } }; $w = 3; say $c()` | `(Any)` | `3` |
| J | `my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w }; $c(); say $f()` | `5` | `5` |

What the rakudo column pins:

1. **Any touch vivifies.** A read (B), a write (I), a bind (G) each give the entry its own
   container, copied from the cell at that moment. After it, the closure's writes to the cell no
   longer reach the variable (B's second read, G).
2. **Entry alone does not.** A closure call between entry and first touch is seen (A, C, D, E).
3. **A closure made at run time is no touch.** J's `$f` captures the frame, and reads `$w` only
   when called, after `$c()`: it vivifies then and sees `5`.
4. **It applies to `@` and `%` too** (D), and to a typed scalar (E).
5. **A declaration with an initializer or a trait vivifies at the declaration** (F, and
   `my $w = 1` in the issue): the initializer or trait application is the first touch.

G and I also show a second mutsu bug, in the other direction: there the entry variable and the
cell are the same container (the closure sees the entry's write). The fix below covers both,
since it decides once, at the first touch, which container the variable is.

The shape is rare (it needs a BEGIN-time closure that writes a scope variable, called before the
scope reads that variable), so the cost of the fix must stay with the variables that have a
static cell.

## 2. Options

### Option A: a per-variable lazy slot, only for variables with a static cell (recommended)

For a scope variable that has a static cell and no initializer, the scope's head does not copy
the cell. It stores a **vivify marker** in the slot that names the cell. Every access the compiler
emits for that variable in that scope goes through one checked op, `VivifyLocal(slot)`, before
the ordinary access: if the slot holds the marker, it makes a fresh container from the cell's
current value (a value copy for `$`, a shallow copy of the cell's array or hash for `@`/`%`,
keeping the declared type and `is default`), stores it in the slot and goes on. Accesses are
reads, writes, binds (`:=` either side), `.VAR`, a reference taken by `\` or by passing the
variable to an `is rw` / `is raw` parameter, and a run-time closure's *read* of it (fact 3: the
closure's own access vivifies, through its outer slot, not its creation).

- Only variables that `cell_access` gives a cell get the marker and the checked op. Every other
  variable compiles as today.
- A declaration with an initializer or a non-default trait keeps today's head: it touches the
  variable at the declaration (fact 5).
- The parse-time path and the prologue path share the head, so the change is one place for the
  head (`decl_from_cell`) and one compiler rule for the accesses.

Pros: exact for every measured case, including G and I. No cost outside the rare variables. Fits
ADR-20690 option A unchanged: the cell is still the static pad's container; only the moment the
entry copies it moves.

Cons: a new value state (the marker) that must never escape the slot: every path that can see a
raw slot (frame introspection, `MY::`, `&?BLOCK` capture, `EVAL` against the frame, the
debugger/`--dump` of a frame) must vivify first or treat the marker as unvivified. The checked op
adds a branch to each access of those variables.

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

Add A, C, D, E, G and I to `docs/rakudo-divergences.md`.

Pros: no work. Cons: six wrong answers kept on purpose, G and I among them, which are wrong in a
way no reading of rakudo explains (the entry variable aliases the static cell).

## 3. Recommendation

**Option A.** It is the MoarVM rule restricted to the only variables where the rule is
observable, so its cost and its risk stay with them. Option B buys generality no measured case
needs, at a VM-wide cost. Options C and D leave measured cases wrong.

## 4. Consequences

- A scope variable with a static cell and no initializer is vivified at its first access in each
  entry, from the cell's value at that moment. Entry itself copies nothing.
- The aliasing of the entry variable with the static cell (G, I) goes away: after the first touch
  the variable is always its own container.
- The vivify marker is a new slot state. It is confined to the compiled frame: anything that hands
  out a slot's value or container vivifies first.
- Closures made at run time see the cell's value as of their first access (J), as on rakudo.

## 5. Implementation plan

1. **The marker and the op.** A `VivifyLocal(slot, cell)` opcode (or a flag on the existing local
   load/store ops for the slots that need it), and the marker value in the slot. Unit tests on the
   op: a marker slot vivifies once, a vivified slot is untouched.
2. **The head and the compiler rule.** `decl_from_cell` emits the marker for an initializer-less,
   trait-less declaration; the compiler emits `VivifyLocal` before each access of a variable whose
   declaration carries the marker (`marks.begin_static` without an initializer), including the
   outer-slot access of a closure. Test `t/control/begin-closure-lazy-static-vivify.t` with rows
   A-J above as `is` checks against the rakudo column.
3. **The escape paths.** Frame introspection (`MY::`, `CALLER::`, `OUTER::`), `EVAL` against the
   frame, `&?BLOCK`, and any debugger dump vivify or show the marker as the unvivified value. One
   test each where a path exists.

Risks:

- A missed access path reads the marker. Mitigation: the marker's `Value` view panics in debug
  builds, so the test suite finds a missed path.
- A loop entry (C) must re-mark the slot on each iteration, as the head runs per entry today.

Close condition for #21236: rows A-J match `raku`, and `docs/rakudo-divergences.md` gains no entry
for them.

## 6. Open questions

- Whether a `state` variable with a static cell follows the same rule (rakudo initializes `state`
  once per closure clone; not measured here).
- Whether `my ($a, $b)` grouped declarations need the marker per element (expected yes; not
  measured).
