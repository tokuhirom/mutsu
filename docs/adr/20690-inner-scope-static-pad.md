# ADR-20690: An inner scope's static pad: a BEGIN-time closure captures the static container

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21122#issuecomment-7644524476)
- **Issue**: [#20690](https://github.com/tokuhirom/mutsu/issues/20690)
- **Related**: [ADR-0134](0134-begin-time-prologue.md) (nested `BEGIN` lifted into the
  prologue with static cells), [ADR-20166](20166-parse-time-unit-pad.md) (the parse-time unit pad),
  [ADR-20414](20414-begin-dynamic-reach-and-stash-at-parse-time.md),
  [ADR-20786](20786-no-begin-overtakes-a-kept-begin.md) (a kept `BEGIN` holds every later one),
  [#21117](https://github.com/tokuhirom/mutsu/issues/21117) (a panic on the same shape)

## 1. Context

A `BEGIN` inside a block, routine or loop runs once, while the unit is compiled. It sees the
block's lexicals in their **static** state: rakudo's compile-time pad of that block. Each later
entry of the block makes a **new frame**, whose lexicals start as copies of the static pad.
A closure that the `BEGIN` makes is attached to the static pad, not to any run-time frame.

Measured on rakudo 2026.11:

```raku
{ my $w = 2; BEGIN my &g = { ($w // "u") ~ $_ }; say g(3) }        # u3
{ my $z; BEGIN my $c = { $z }; $z = 3; say $c() // 'static' }        # static
sub g { my $q = 1; BEGIN my &r = { $q }; r() // 'static-sub' }; say g();   # static-sub
{ my $w = 2; BEGIN $w = 9; my &k = BEGIN { -> { $w } }; say k() }   # 9
sub f { my $x; BEGIN $x = 5; $x // 'undef' }; say f(); say f();    # 5 5
for 1..3 { my $w; BEGIN my $c = { $w = ($w // 0) + 10; $w };
           say "entry sees {$w // 'u'}"; $c() }
# entry sees u / entry sees 10 / entry sees 20
```

These outputs pin three facts:

1. **A BEGIN-time closure holds the static container.** The block's run-time assignment (`$w = 2`,
   `$z = 3`) is to the entry's own container and does not reach the closure.
2. **Every entry copies the static container's current value.** `f()` sees `5` both times. In the
   loop, the closure's writes to the static container show up in the *next* entry's start value.
3. **What a `BEGIN` writes is in the static state**, which is today's behaviour (`f()` gives `5`).

mutsu gets fact 3 right and facts 1 and 2 wrong for closures (`23`, `3`, `1`, `2`, `11 11 12 12`).
ADR-0134 already models the static state. Each inner lexical a lifted `BEGIN` reaches gets a
**static cell**: a unit-level slot that stands for the static value. Today, though:

- **In the prologue lift**, the lifted body declares the inner name, *copies* the cell into it, and
  copies it back after the body. A closure therefore captures the lifted block's local copy. An
  `@`/`%` name is already *bound* to its cell, not copied (#10333).
- **In the parse-time run** (`src/runtime/compile_time_begin.rs`), inner-scope variables are
  "parse-time copies". A body that makes a closure over one is declined ("a closure keeps a
  parse-time copy of a block variable"), and so is a body that stores into a stash entry. A declined
  nested `BEGIN` stays in the prologue. Under ADR-20786 it then holds every later `BEGIN` of the
  unit in the prologue too.

So this is not a local bug. It is the one shape of the static state that neither path models, and
each decline it causes keeps later `BEGIN`s out of parse time (#20166).

## 2. Options

### Option A — the static cell *is* the inner scope's static pad container (recommended)

Make every inner lexical that a `BEGIN` reaches a static cell, and treat it as the container of
rakudo's static pad. Never copy it:

- **In the parse-time run**, the inner name is bound to its cell, the way ADR-20166 binds a unit name
  to its unit-pad container. A closure the body makes captures the cell. The cell lives in the
  compile-time loader's pad, next to the unit pad entries, keyed by the declaration site.
- **In the prologue lift** (when a `BEGIN` still runs there), the lifted body *binds* the inner
  scalar to its cell, as it already does for `@`/`%`. The copy-back after the body is deleted.
- **On every entry of the scope**, the declaration starts from the cell's *current* value in a
  fresh container: a value copy for `$`, the bound object for `@`/`%` (#10333). This is today's
  entry rule. It already gives fact 2 once the closure writes the cell itself.
- **The unit adopts the cells** (ADR-20166 §2.2 for inner scopes), so the parse-time run and the
  unit's run use one container per inner lexical.

Pros: a small change to two existing mechanisms that already agree on what a static cell is. Both
declines go ("a closure keeps a parse-time copy", "a stash entry may keep a parse-time copy"), so
more nested `BEGIN`s run at parse time (#20166's close condition). It matches all of 1-3 above,
including the loop case.

Cons: a static cell must now outlive the parse. It is captured by closures that the program can
keep. That holds already for `@`/`%` cells. The cell is per declaration *site*, so a scope cloned
into several closures (a block inside a sub called many times) shares one static container. That
is exactly rakudo's static pad, but it must be stated and tested.

### Option B — a real static frame per inner scope in the VM

Give each block that holds a `BEGIN` a frame object for its static pad, built at parse time. Closures
made at BEGIN time capture that frame, and each run-time entry clones its lexicals from it
(rakudo's `p6staticouter` / `clone` model).

Pros: the exact rakudo model, and general. A routine declared in the scope, a `state` variable and
deeper nesting all fall out of it.

Cons: a block's slot layout is decided by the compiler after the parse. Building its frame at
parse time needs the incremental compile that ADR-20166 §4 rejected for the unit frame. Entry would
also have to clone from a heap frame instead of initializing slots, a VM-wide cost for a rare shape.
The static cells already give the same observable result for the lexicals a `BEGIN` reaches. Only
those can differ from a fresh entry.

### Option C — keep the declines and record a divergence

Leave mutsu's answer (`23`) and add the case to `docs/rakudo-divergences.md`.

Pros: no work.

Cons: a wrong answer kept on purpose. The declines also keep every later `BEGIN` of such a unit in
the prologue (ADR-20786), which blocks #20166's close condition.

## 3. Recommendation

**Option A.** It finishes ADR-0134's static-cell model instead of adding a second one. The cell
becomes what it has stood for since #10333 made `@`/`%` cells bind: the static pad's container.
Option B solves the same observable problem at a much higher VM cost, for lexicals no `BEGIN`
reaches (and which a fresh entry already gets right).

## 4. Implementation plan

1. **Bind, don't copy, in the prologue lift.** `src/runtime/begin_prologue/nested*`: the lifted
   body binds an inner `$` name to its static cell, and the copy-back is removed. Entry-time
   initialization from the cell is unchanged. Tests:
   `t/routines/closure/begin-closure-captures-static-pad.t` (path per
   `scripts/migrate-t-layout.py --where`), with the six measured cases above as `is` checks against
   the rakudo outputs.
2. **The parse-time run binds inner names to cells owned by the loader's pad.**
   `compile_time_begin.rs`: the `scope_copy` names get loader-owned cells keyed by declaration site,
   not copies. Delete the two declines. The unit's compile of the scope adopts the cell for the
   entry-time initialization, instead of creating one (the ADR-20166 §2.2 adoption, applied to
   inner sites). `MUTSU_TRACE=begin` must no longer report "a closure keeps a parse-time copy of a
   block variable" for the measured cases. Re-run the B26 survey (`MUTSU_TRACE=begin` over the
   `t/` files that mention `BEGIN`) and quote the kept-count drop in the PR.
3. **Close #21117** if its panic (a closure that assigns the block variable) is gone after slice 1
   or 2. Otherwise fix it on its own.

Risks:

- A `BEGIN` closure stored in a stash (`our $set = -> $x { $v = $x }`) and called from outside
  writes the cell. Every later entry then starts from that value (rakudo: `h()` prints `u` before
  the call and `7` after `$set(7)`). Pin it in the slice 1 test.
- A typed inner scalar (`my Int $w`) needs its cell to carry the type and `is default`, as the
  unit pad does (ADR-20166 §2.1).

Close condition for #20690: the measured cases match `raku`, and neither decline message is emitted
by the parse-time path.

## 5. Open questions

- A `state` variable of the scope stays refused, as in ADR-20166 §5, until a measured case needs it.
