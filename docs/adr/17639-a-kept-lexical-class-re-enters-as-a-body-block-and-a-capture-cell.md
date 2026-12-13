# ADR-17639: A kept lexical class re-enters as a block of its routine and one capture-cell write

- **Status**: Accepted (2026-12-13, by tokuhirom)
- Related: #17639 (the carrier), #16978 (`registration_class_site`: a purely
  declarative `my class` is kept across entries), #18070 (the `per_entry` mode
  of `run_class_body`), #22000 (slice 1 of #17639, no decision), ADR-12529
  (frames resolve names through the static link), ADR-0019 (the class
  declaration plan).

## 1. Context

A `my class` written in a routine body executes its `RegisterClass` op on
every entry of that routine. #16978 keeps the registered class when the body
is purely declarative, and #18070 keeps it when the body also has statements,
running only those statements per entry (`run_class_body` with
`per_entry: true`). Both still do two expensive things on every entry, and
the close condition of #17639 (its repro within 3x of rakudo on a release
build) is far away:

```raku
sub f($x) { my class C { my $y = 1; method m { $x + $y } }; C.m }   # "body" shape
sub f($x) { my class C { method m { $x + 1 } }; C.m }               # "static" shape
for ^2000 { f($_) }
```

Release build, callgrind, main `aa513c951` plus #22000, instructions per
call of `f` (the script's own startup subtracted):

| shape | mutsu Ir/call | `sub f($x) { $x + 1 }` alone |
| --- | ---: | ---: |
| body | ~140,000 | ~1,500 |
| static | ~91,000 | |

rakudo 2026.11 runs the body shape at about 2.3 µs per call (0.0046 s for
the 2,000 calls, timed inside the script with `now`); mutsu takes 0.043 s.
3x of rakudo is 0.0138 s, which at this box's rate is about **47,000 Ir per
call: a required multiple of 3.0 for the body shape**.

Where a body-shape call goes:

| part | Ir/call | why it runs per entry |
| --- | ---: | --- |
| `run_class_body` (per-entry walk) | ~41,000 | class scope, enum scope, forget and re-persist the statics into `package_lexicals`, one `run_compiled_block_raw` per statement chunk, nested-name restore; ~22 `Symbol::intern` |
| `capture_declared_method_envs` | ~10,700 | builds an `Env` per method and writes it into every `MethodDef` through `map_user_methods_in_place` |
| the `C.m` call | ~37,000 | the same call on a top-level class costs ~16,000; the rest is a cold method cache |
| `inject_class_body_statics` | ~4,000 | the statics reach the method by being written into its env on each call |
| rest of `exec_register_class_op` | ~18,000 | site check, type-name binding, bookkeeping |

The cold cache is structural, not a stray bump: `map_user_methods_in_place`
bumps `Registry::method_generation` because it rewrites `MethodDef`s, and
every cached resolution holds an `Arc<MethodDef>` clone that would otherwise
keep the previous entry's capture. Suppressing the explicit re-entry bump in
`vm_typedecl_ops.rs` alone changed the total by 0.7%. The bump empties every
method, multi-dispatch and plan cache in the program, so the call then
re-resolves through `resolve_via_sequence_cache` and re-installs its call
plan.

What rakudo does, checked on 2026.11 (mutsu already agrees on all four):

1. One type object per declaration: `sub g { my class D {}; D }; g() === g()`
   is `True`.
2. A class-body `my` is per entry:
   `sub f($x) { my class C { my $y = $x * 10; method m { $x + $y } }; C.m }`
   gives `11` then `22`.
3. A method reads the most recent entry's frame: after
   `my $a = g(1); my $b = g(2)` with `method m { $x }`, both `$a.m` and
   `$b.m` are `2`.
4. Recursion: in `sub r($n) { my class C { my $y = $n; method m { $y } };
   my $inner = $n > 0 ?? r($n-1) !! "-"; "{C.m}/$inner" }`, `r(2)` is
   `0/0/0/-`: the outer entries see the innermost entry's `$y`.

So per declaration site there is one class and one "current frame" that its
methods read, replaced on every entry. That is a cell, not a class rebuild.

## 2. Decision

### D1. A kept class's methods read their capture from one per-site cell

A `MethodDef` registered by a lexical class declaration that the site
machinery can keep (`reentry_header_is_static`, both the static and the
per-entry case) carries a **site capture cell** shared by all the methods
of that registration:

- The cell is created by the full registration and holds the `Env` that
  `capture_declared_method_envs` builds today (one per method, so the cell
  holds the per-method envs keyed as the capture pass keys them).
- A re-entry that keeps the class writes the new envs into the cell. It does
  not touch any `MethodDef` and does not bump `method_generation`; every
  cached `Arc<MethodDef>` reads the current cell, so the caches stay warm and
  stay correct.
- A full registration of the same storage name (a stamp mismatch) builds new
  `MethodDef`s with a new cell and bumps the generation, as today.
- A method installed through the MOP (`^add_method`, marker other than `1`)
  keeps its own `captured_env` and gets no cell, as today.
- Call-time readers go through one accessor (`MethodDef::capture_env()`:
  the cell when present, else `captured_env`), so the ~100 `captured_env`
  uses that build or copy definitions are not touched.

### D2. A per-entry class body runs as a block of the declaring routine

For a declaration whose header is static, the compiler lowers the body's
per-entry part (its `my`/`state` declarations, plain statements, body
`sub`s and LEAVE phasers) into the declaring routine's own bytecode, as a
nested block emitted right after the `RegisterClass` op:

- The block's `my`s are slots of the declaring frame, like any nested
  block's. A method that reads `$y` reads an outer lexical, which the
  capture pass already boxes into a shared cell and captures (into the D1
  cell) exactly as it does `$x`. Such a class persists nothing into
  `package_lexicals` and injects nothing per method call.
- **Write order is fixed: the cell is written where the `RegisterClass` op
  runs, then the body block runs.** Neither happens at routine entry. A call
  made in a later entry before the declaration is reached reads the previous
  entry's frame and statics, as in rakudo 2026.11 (mutsu agrees today):

  ```raku
  my $K; my $have = False;
  sub f($x) { my $r = $have ?? $K.m !! "none";
              my class C { my $y = $x * 10; method m { "$x/$y" } };
              $K = C; $have = True; $r }
  print f($_), " " for 1..3;    # none 1/10 2/20
  ```

  The static shape (`method m { $x }`, no body statement) gives
  `none 1 2`. Both are regression tests of the D1 and D2 PRs.
- Emitting the block after the registration matches rakudo, which installs
  methods at compile time and runs body statements at entry: a body
  statement that calls `C.m` finds the method.
- The block is compiled with the class as its package, so `$?CLASS`,
  `$?PACKAGE` and `::?CLASS` mean what they mean in the body today.
- The first entry uses the same block: the full registration no longer runs
  these statements, so there is one path and no first-entry special case.
- A body with anything else keeps today's `run_class_body` path: a
  `token`/`rule`, a nested type declaration, an `our` declaration, a
  parameterized `does`, a code alias, a `proto`, or a BEGIN-time phaser. The
  predicate lives next to `body_runs_per_entry` so the two cannot drift.

### D3. What a re-entry is

With D1 and D2, the re-entry of a kept class is: the site-stamp check, the
type-name binding, the body block (if any) and one cell write. Its target is
a few thousand instructions besides the body's own statements.

### D4. Everything else the generation bump refreshes today

Dropping the bump on re-entry is only sound if nothing else per entry relies
on it. Each such consumer, and how this ADR treats it:

| Consumer | Today | Under this ADR |
| --- | --- | --- |
| Method captures (`capture_declared_method_envs`) | rewritten into each `MethodDef`, then bump | the D1 cell |
| `token`/`rule` captures (`capture_declared_token_envs`) | written into the token defs per entry | nothing to write for a kept class: `reentry_keeps_type` rejects a body `token`/`rule`, so such a class is fully re-registered (and bumps) as today. A later change admitting them puts their capture in the same cell |
| Attribute initializers, `where` constraints and `is default` (`has $.z = $x * 10`, `has &.cb = { $x }`) | an expression that reads the declaring frame makes `reentry_header_is_static` false | unchanged: such a class is fully re-registered on every entry and bumps. An initializer that reads no frame lexical has nothing per entry |
| `attr_var_defaults_current` (keyed by `method_generation`, `runtime_var_default.rs`) | invalidated by every re-entry bump | stays current across re-entries, which is correct: a kept class's attribute defaults read no frame lexical (row above) |
| BUILDPLAN (`buildplan_of`) | derived per call unless the MOP stored one; its BUILD/TWEAK entries are methods | BUILD/TWEAK read their capture through the D1 cell like any method; nothing is cached against the generation |
| Private methods and multi candidates of a kept class | rewritten and flushed with the rest | the same cell: every user `MethodDef` of the registration shares it |

The D1 PR adds these shapes as regression tests; each already gives the
same output on rakudo 2026.11 and mutsu v1.0.0: attribute defaults
(`10 20`), a `where` constraint (`ok bad`), private and multi methods
(`1i1s1 2i2s2`), a body `my sub` (`100 200`), `TWEAK` (`tw1 tw2`), an
object kept from an earlier entry (`(2 2)`) and an attribute closure
(`1 2`).

## 3. Consequences

- Projected body-shape cost: ~140,000 minus `run_class_body` (~41,000),
  minus the cold cache (~21,000), minus the capture rewrite and statics
  injection (~14,000, replaced by a cell write), minus most of the remaining
  registration bookkeeping, which is about 50,000 Ir per call. That is
  about 2.8x of the 3.0x needed, so **this ADR may stop short of the goal**
  (about 3.2x rakudo instead of 3x). The remainder is the ~16,000 Ir of a
  warm method call, which is the same on a top-level class and is filed as
  its own `todo:perf` issue instead of growing this ADR; #17639 closes only
  when its own condition is met.
- D1 adds a lock read and an `Arc` clone to every method call on a kept
  class, the static shape included. The D1 PR's A/B measures that cost on
  both shapes and on a top-level class (which has no cell and must not move).
- The static shape gains the D1 part alone (no cold cache, no `MethodDef`
  rewrite), which also helps the CSS::Module action-method case that
  motivated #16978.
- A method that runs after its routine returned, or from another entry,
  reads the latest entry's frame, as in rakudo (§1, points 3 and 4).
- Two threads entering the same routine share one cell; the last write wins,
  as with rakudo's per-site closure. The cell's lock is held only for the
  write or for cloning the `Env` handle out (an `Arc` bump).
- `package_lexicals` no longer mirrors these classes' statics. A reader that
  relied on it (`package_scope_lexical` during the body) is replaced by the
  slot reads of D2; the statics of non-eligible bodies are unchanged.

## 4. Alternatives rejected

- **A per-owner method generation.** The entries a re-entry invalidates are
  `C`'s own (their capture changed), so a per-owner flush still leaves `C.m`
  cold on every call. It only spares unrelated classes.
- **Patching cache entries in place on re-capture.** About 25 caches hold a
  `MethodDef` or a plan derived from one
  (`refresh_method_caches_for_generation` lists them). Missing one serves a
  stale frame silently, and each new cache would have to remember the rule.
  The cell makes staleness impossible by construction instead.
- **More slices inside `run_class_body`.** By the arithmetic of the perf
  skill (§5a), removing all of `run_class_body` is worth 1.4x of the 3.0x
  needed, and #22000 already showed the per-slice size (4.4%).
- **A new class per entry.** Breaks `g() === g()` (§1, point 1).

## 5. Open questions

- The cell type: `Arc<RwLock<…>>` is the default; whether the interpreter's
  thread model allows something cheaper is decided in the D1 PR.
- Whether D2's eligibility can cover a body `token`/`rule` later (grammar
  action classes in routines), as a follow-up.
