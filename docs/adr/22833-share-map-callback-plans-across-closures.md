# ADR-22833: Cut a small `.map`'s fixed cost: shared plans, memoized captures, one-allocation Seqs, slot-bound params

- **Status**: Accepted (tokuhirom, 2026-12-20); Amendment 1 Accepted (tokuhirom, 2026-12-20); Amendment 2 Accepted (tokuhirom, 2026-12-22)
- **Date**: 2026-12-20
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22833](https://github.com/tokuhirom/mutsu/issues/22833)

## 1. Context

`small-list.map(BLOCK).join` (or `.sum`, `.list`, a `for` over it) is everywhere in Raku code. A
deferred `.map` over a two-element array costs mutsu about 36k instructions more than making the
two calls by hand. On this box that is ~5.9 µs per `.map`. rakupp takes ~2.1 µs and rakudo
~1.7 µs (this box runs about 2x slower than when the issue was filed, for every implementation).
#22833's close condition is a `.map` overhead of at most 2x rakupp, which here means ≤ 4.2 µs:
the overhead must lose about 29%, roughly 10.5k Ir.

Two slices are in: PR 22837 (seq flags, `native_rw_map_body` memo, `ObjAt` attr map) and
PR 22881 (callback check in place, `===` same-word shortcut). A third, PR 22896, landed while this
ADR was in review: a closure whose body and parameters read nothing through its captured env
(`*.WHICH`, `* * 2`, `-> $x { $x + 1 }`) is built with an empty env, and every closure of such a
body shares one inline map plan kept on the body's chunk. It takes ~7k off the repro
(`@a.map(*.WHICH).join` 49.6k -> 42.6k per iteration). The rest has no single lump.
Callgrind on `@a.map(*.WHICH).join` minus the hand-written form, profiling build, slope N=1000 vs
6000:

The table below was measured before PR 22896. Its first and third rows are what that PR removed
for a capture-free callback; they remain as they are for a callback that captures something
(`-> $x { $x + $offset }`).

| Per `.map` | Ir | Where |
| --- | --- | --- |
| Callback closure, built per evaluation of `*.WHICH` | ~5.6k + 1.5k drop | `exec_make_lambda_op` -> `build_closure`; `capture_closure_env` -> `Env::layered_capture` 3.6k |
| Seq structure | ~4k | `SeqBody` -> `Arc<SeqCore>` -> `Generations` (a graveyard `Vec<Arc<Generation>>` under a `Mutex`) -> `Arc<Generation>`, built and dropped |
| Inline loop plan, rebuilt for every Seq | ~3.2k | `inline_loop_plan`; ~2k of it is the capture walk |
| Per-pull env work | ~3k | the callback's parameter and `$_` bound by name: `Tier::insert` (with a map allocation in a fresh tier), `enter/leave_inline_loop_env` save/restore |
| `.join` consuming the Seq | ~6k | `consume_seq_for_call`, `try_native_method` -> `join_items` |

Each row is ordinary machinery doing its job in a general way. Together they are the gap.

## 2. Decision

Four changes, landed as four slices. Each is measured on the #22833 repro, and each keeps a
runtime switch and a debug cross-check where it caches anything.

### D1. A capturing callback's inline plan is shared across the closures of one block

PR 22896 already shares one plan per body for capture-free closures (`SharedInlinePlans`). This
decision extends the sharing to closures that capture, which need the per-capture half below.

`InlineLoopPlan` lives in the Seq's own `MapGrepPlanSlot`, keyed by the callback's `SubData`
address. A block evaluated in a loop is a new closure each time, so the plan is never found again.

- The static half (compiled body and fns, `param_syms`, `temporaries`, the topic analysis) is
  memoized on the block's `CompiledCode` by `(kind, lexically_in_routine)`. Its inputs never
  change once the code is built.
- The per-capture half (`captures`, `block_authoritative`) reads only the closure capture's keys,
  the static free-variable set, and whether each value is a `ContainerRef`. A capture made by
  `layered_capture` is a small `own` map plus shared immutable `Arc<CaptureSys>` layers. D2 below
  makes captures of one site in one unchanged frame the *same* `Env`, so the per-capture half is
  cached by that `Env`'s identity: one pointer compare, with no shape hashing.

Saves ~2.8k.

### D2. A closure creation site reuses its last capture while the creating frame is unchanged

A capture-free closure no longer captures at all (PR 22896), so this applies only to a closure
that does capture.

`capture_closure_env` rebuilds the same `Env` for every evaluation of a block in a loop: the same
probed free variables, the same narrow tiers and the same layer memos. The capture's *values* can
only differ if a tier on the creating chain was written in between, and free variables held in
slots are overlaid afterwards by `finish_closure_capture`, which keeps running per creation.

- Every `Tier` gets a `version: u64`, bumped by each mutator. Every write already goes through
  `Tier`'s methods, because they invalidate the `capture_sys` memo the same way; the version bump
  goes beside that invalidation. A test enumerates the mutators.
- The creation site (the `MakeLambda` / `MakeBlockClosure` / `MakeAnonSub` op's `CompiledCode`
  slot) keeps its last capture with the chain it was taken from: each tier's pointer and version.
  While they match, the site hands out a clone of that `Env`, which is an `Arc` bump since the
  capture is copy-on-write (`Env::cow_mut`). Otherwise it captures afresh and replaces the memo.
- Only for the `layered_capture` path. The reflective whole-env capture, an `EVAL` unit's capture
  and the tombstone fallback are unchanged.
- The closure object itself is still new each time (`[===]` of three `*.WHICH` from a loop is
  False in rakudo too).

Saves ~2.8k of the 3.6k capture.

### D3. A Seq built by `.map` is one allocation until it gets a second generation

A deferred Seq allocates the `SeqBody`, an `Arc<SeqCore>`, a graveyard `Vec` and an
`Arc<Generation>`, and frees them all again. The graveyard exists so that a Seq re-reified
concurrently keeps earlier generations alive for readers still holding them. Almost every Seq only
ever has one generation.

- `Generations` holds its first generation inline. The graveyard `Vec` and the `Arc<Generation>`
  are made only when a second generation is installed, at which point the inline one moves into
  the graveyard as today. `live` points at the inline slot until then. That pointer is stable,
  because `SeqCore` is behind its `Arc` and does not move.
- The memory-safety argument of the graveyard is unchanged: a generation is freed only with its
  `SeqCore`. The inline generation lives exactly as long as the core, as the first graveyard entry
  does today.

Saves ~2.5k.

### D4. Inline-loop parameters bind to the body's slots, not by name

A `topic_env_free` plan already seeds `$_` into a local slot and binds nothing by name. The
callback's own positional parameters (`*.WHICH`'s `$_`-less param, `-> $x { ... }`) still go
through `env.insert_sym` per element, and `enter/leave_inline_loop_env` saves and restores them
by name.

- The compiler already gives each parameter a local slot. When the body reads a parameter only
  through its slot (the same analysis as `code_reads_topic_only_from_slot`: no by-name read, no
  closure over it, no `EVAL`/`CALLER`/`OUTER` reach), the plan marks it `slot_bound`. The loop
  seeds the slot and leaves the name out of `temporaries`.

Saves ~2.5k (the `Tier::insert` with its map allocation, and the save/restore pair).

### D5. Debug cross-checks and switches

- D1: a debug build also builds the plan the old way on every cache hit and compares the fields
  (`debug_assert!`, not `panic!`, per the panic-surface ratchet).
- D2: a debug build also captures afresh on every memo hit and compares keys and values (`===`).
- D4 is a static analysis: its fixture is a set of bodies that read a parameter every by-name way
  (`EVAL '$x'`, `&?BLOCK`, a nested closure), each checked against rakudo.
- `MUTSU_MAP_PLAN_SHARE=off` turns off D1, and `MUTSU_CAPTURE_MEMO=off` turns off D2. Each is
  read once per process.

## 3. Expected gain

| Slice | Ir saved per `.map`, capture-free callback (repro) | capturing callback |
| --- | --- | --- |
| PR 22896 (done) | ~7k | 0 |
| D1 shared plan | 0 (done by PR 22896) | ~2.8k |
| D2 capture memo | 0 (no capture left) | ~2.8k |
| D3 one-allocation Seq | ~2.5k | ~2.5k |
| D4 slot-bound params | ~2.5k | ~2.5k |
| Total | ~12k of ~36k overhead | ~10.6k |

For the repro (a capture-free `*.WHICH`), PR 22896 plus D3 and D4 is ~12k, a third of the
overhead, past the ~10.5k the close condition needs with a small margin. D1 and D2 do not move
the repro any more; they bring the same saving to callbacks that capture, which are as common in
real code. So the slices land in the order D3, D4, then D1 and D2. The Ir-to-wall mapping is estimated: the saved work is mostly allocation
and hash-map traffic, which costs more per instruction than average, so wall should drop at
least in proportion. If the measured overhead is still above 2x rakupp after D4, the next item is
the `.join` consume path (~6k, `consume_seq_for_call` and the generic native-method dispatch),
recorded on #22833.

D2 and D4 reach beyond `.map`. D2 applies to every closure created in a loop (callbacks passed to
`sort`, `first`, `grep`, user higher-order routines, `start` blocks). D4 applies to every
inline-loop callback, `for` bodies taking the inline path included. On Anton's 1D-integrals the
`.map`/`.kv.map` lines are ~5% of the run, so the direct effect there is ~1-2%.

## 4. Risks

- **D2 is the risky part**: a memo hit after a write the version did not see would hand a closure
  a stale captured value. That is a wrong-answer bug. The mutator enumeration test, the debug
  cross-check on every hit across the whole test suite, and the switch are there for it. A
  write that bypasses `Tier`'s methods would already break the `capture_sys` memo today, so D2
  adds no new class of hazard. It does make an existing one more visible.
- **D3** changes a memory-safety-sensitive structure (generations read without a lock).
  The invariant it relies on (the inline generation dies with the core) is the one the graveyard
  states today. It gets a loom-free concurrency test: re-reify from two threads while a reader
  holds the first generation.
- **D1** stale plan: guarded by the D5 cross-check and switch.
- **D4** misclassifying a parameter as slot-only: guarded by the fixture; the analysis reuses the
  topic one, which has run since #19323.

## 4a. Implementation notes

- **D3** landed with the first generation in a `OnceLock<Generation>` beside the graveyard.
  `live` stays null while the inline generation is the newest, so no pointer ever points into the
  store itself (it is built and then moved into `SeqCore`). Measured on the release profiling
  build, `@a.map(*.WHICH).join` over two elements: 41.9k -> 41.6k Ir per call, malloc 1.02k -> 0.93k.
  This is much smaller than the 2.5k estimated: an Array receiver takes the rw map loop, whose
  result is collected eagerly, so most of these Seqs never got a second allocation to save.
- **D4** is not implemented. The body of a realistic callback reads its parameters by name, not
  only through the slot. For example `-> $i, $p { $p.WHICH }` compiles `$p.WHICH` to
  `CallMethodMut` with `target_name_idx = "p"`, and its write-back prologue reads the env by
  that name. A slot-only analysis therefore admits only arithmetic bodies such as
  `-> $i, $p { $i + $p }`, which `topic_env_free` and the map kernels already cover. The
  per-element env bind it would remove measures about 1.7k of 41.6k (`insert_sym`,
  `Tier::insert`, `cow_mut`). To reach it, `CallMethodMut` would first need a slot-only
  write-back for slot-bound targets. That is a separate change to the method-call path; record
  it as a follow-up rather than widening this ADR (#22907).

## 5. Alternatives considered

- **Reuse the closure object at its creation site while nothing else holds it** (strong count 1):
  saves the `SubData` build too, but the `$/` capture and per-frame state of a block make the
  soundness argument much larger than D2's, for ~2k more.
- **Cache the plan by a hashed shape token of the capture** (the first draft of this ADR): needed
  hashing on every lookup and a second invariant. With D2 the capture `Env` itself is stable,
  and its identity is the key.
- **Compile `X.map(*.m).join` to a fused loop**: changes the interleaving of the callback's and
  `.Str`'s side effects, which is observable for user types.

## Amendment 1 (2026-12-20): key the shared plan on the capture's shape, drop D2

### What the measurement showed

Before implementing D1 and D2, I measured the shape they were meant for: a callback created inside a
method that is called many times (the 1D/nD pattern):

```raku
method ev(@a) { @a.kv.map(-> $i, $p { $i + $p * $!k }).sum }
```

On the release profiling build (callgrind slope, N = 2000 vs 6000), one `ev` call costs 76.2k Ir. The
same body without the `$!k` capture costs 63.8k. Inside the 76.2k:

| part | Ir per call |
| --- | --- |
| `build_closure` (all) | 7.7k |
| of which `capture_closure_env` | 3.8k (`layered_capture` 3.3k) |
| `build_inline_loop_plan` (all) | 5.0k |
| of which the capture walk (`for_each_capture_entry_sparse`) | 3.4k |
| `enter` + `leave_inline_loop_env` | 4.0k |

Every call of `ev` runs in a new frame, so its tiers are new allocations.

- **D2** reuses a capture while the *same* frame's tiers are unchanged. Here that never happens: the
  frame is different on every call, so D2 never hits.
- **D1**'s per-capture half is keyed on the capture `Env`'s identity, which only D2 would have made
  stable. Without D2 it never hits either.

The two decisions only pay off for a closure created repeatedly in one long-lived frame (a `while`
loop in the mainline), which is not where the time goes.

### A1. The per-capture half is keyed on the capture's shape

What the per-capture half of a plan (`captures`, `block_authoritative`) reads from a capture depends
only on these inputs:

- the keys of the capture's own overlay (`Env::inner`), and for each of them whether its value is a
  `ContainerRef` (`capture_wins_over_caller` reads nothing else from the value);
- the tombstones of the overlay;
- the fallback layers. A layer is a shared, immutable `Arc` (the tier's memoized system names, its
  `hidden` set and its `above_base` flag), so its pointer stands for its contents;
- the dynamic base (`dyn_base`, or the global base);
- the closure's `authoritative_captures` and `own_cell_captures`;
- the static inputs D1 already lists (`CompiledCode`, loop kind, `lexically_in_routine`,
  `topic_per_element`).

Two closures created by two calls of `ev` agree on all of these. The overlay holds the same names
(`self`, `$_`, `$/`, the free variables), the frame tier's names come from the same declaration, and
the layers are the same `Arc`s. The program scope's layer stays shared as long as the program scope
writes no system name, which is the condition the existing `capture_sys` memo already relies on.

- `CaptureShape` is a value built by the capture view: the overlay's keys, each with its
  `ContainerRef` bit, sorted by symbol id; the tombstones; and the layers and base as `Arc` clones.
  It holds the layer `Arc`s, not their addresses, so an address cannot be reused while the memo
  lives. Building it is O(own keys + layers), a few entries, with no walk of any layer's index.
- The block's `CompiledCode` keeps a small memo (at most 4 entries, replaced in LRU order) from
  `(static key, CaptureShape, authoritative, own cells)` to `Arc<InlineLoopPlan>`. This is the same
  table as PR 22896's `shared_inline_plans`, widened to carry a shape. A hit returns the plan with no
  capture walk.
- The memo covers only a closure whose captured env is a capture view (`fallback` set, no `parent`).
  That is every closure from `layered_capture`. A flat or reflective capture builds its plan as
  today.
- Values are never part of the plan. The loop still installs the capture's *values* from the
  closure's own env each time (`enter_inline_loop_env`), so sharing the plan shares no value.

Expected: the plan drops from 5.0k to about 0.5k (the shape build and one compare), so about
4.5k of the 76.2k (-6%).

### A2. D2 is withdrawn

No variant of D2 hits in the measured shape, because the capture's *values* (`self`) differ on
every call. The capture itself (3.8k) stays. Cutting it would need a capture that is not a copy at
all, such as linking the closure to the creating frame's activation, which is a different design.

### A3. D5 for the shape key

- `MUTSU_MAP_PLAN_SHARE=off` (D5) also turns the shape memo off.
- In debug builds every shape hit also builds the per-capture half afresh and asserts that its
  `captures` and `block_authoritative` equal the memoized plan's. This is the same check D5 already
  gives D1.
- A fixture exercises the cases where the memo must not reuse a plan: one call where a captured
  name is a `ContainerRef` (`is rw` / a cell) and one where it is a plain value; a captured name
  that shadows an outer system name; and a closure created at program scope next to the same body
  created in a routine.

### A4. #22907 is the next step, not a deferral

D4's blocker is structural. `CallMethodMut` on a slot-bound target reads and compares the env
binding by name around the call (`attr_container_op_prologue` / epilogue). That affects every inline
loop and every lean frame that would like to keep parameters slot-only, not only `.map`. Once A1
lands, I will design and implement #22907: a slot-only write-back for a `CallMethodMut` whose target
is a slot-bound parameter, followed by D4 on top of it. It gets its own amendment if it turns out to
need a design decision.

### Risks

- A stale plan if a shape input is missed. The debug cross-check (A3) runs on every hit in the whole
  debug test suite, which is where a missing input would show.
- Memory: each memo entry holds its layer `Arc`s alive. The memo is bounded at 4 entries per block,
  and those layers are the system-name memos of tiers that were alive when it was built.

## Amendment 2 (2026-12-22): a lean pull for env-untouched map bodies, and one WhateverCode per `.map` site

- **Status**: Accepted (tokuhirom, 2026-12-22)

### Where the overhead is now

This was measured after D3, D4 (#22907), A1 and two more PRs. PR 23012 added the `.join`/`.sum`
consumer lane. PR 23017 stopped the plan from installing `__mutsu_callable_type` in the consuming
frame, and lets a slot-only, capture-free body skip `enter`/`leave_inline_loop_env`. Callgrind on
the profiling build, slope N = 1000 vs 6000, two-element `@a`:

| repro | Ir per iteration | hand-written | map overhead |
| --- | --- | --- | --- |
| `@a.map(* ~ "x").join` (slot-only body) | 26.2k | 8.6k | 17.6k |
| `@a.map(*.WHICH).join` (issue repro) | 37.5k | 17.1k | 20.4k |

Wall on this box, same repro: mutsu's overhead is 3.35 µs, rakudo's 1.87 µs, rakupp's 0.39 µs. The
close condition (≤ 1.8 µs) needs the overhead at about 11k Ir, so about 7-10k Ir more has to go.

Inside the 17.6k of the slot-only case, per `.map`:

| part | Ir | what it does for a slot-only body |
| --- | --- | --- |
| Seq consumption layers (`reify_or_consume_seq_target*`, `SeqBody::take`, generations, `pull_seq_source*`, `pull_map_grep_rest_into`) | ~3.8k | general lazy-pull machinery for one eager pull of two items |
| `run_map_grep_chunk_body` setup outside the items (package guard, unit switch, `fatal`, plan lookup, `native_rw_map_block_shape`, `MapGrepItems::slice`, `with_nested_registers`, phaser bookkeeping, Vec drops) | ~4.5k | none of it can matter: the body has no names, no phasers, no state |
| per item outside the body (`closure#11`: authoritative/owned clones, writeback closure, `reify_finite_pipe_value`, `push_map_value`, seeds Vec) | ~1.05k x 2 | |
| `run_reuse_seeded` around a 3-op body | ~0.9k x 2 | |
| `MakeLambda` -> `build_closure` + the closure's drop | ~2.5k + ~1.3k | a capture-free WhateverCode, identical every time |
| `.map` call (`map_rw_writeback_seq`) + Seq drop | ~1.6k + ~1.5k | |

`*.WHICH` cannot use any slot-only path: its body is `CallMethodMut` on the WhateverCode's `_`
parameter, which resolves its receiver place by name, so the plan keeps binding `_` in the env for
every item (A4, #22907's remaining half).

### Review findings that shaped this amendment

The first draft assumed a slot-only body never reaches user code. It does: `* ~ "x"` calls a user
`.Str`, `* + 1` a user `infix:<+>` candidate or `.Numeric`, and any operator can die with a
backtrace. So this amendment keeps every guard that user code can observe, never re-runs a body, and
drops the first draft's B3 (below).

### B1. An env-untouched body gets a lean per-item loop inside the existing pull

`eval_map_over_items_rw_into` keeps its entry, its Seq consumption layers and its whole setup: the
package guard, the unit switch, the `fatal` swap, `with_nested_registers`, the state scope, the
`authoritative`/`owned` frame fields. What changes is the per-item loop, for a plan that is
*env-untouched* (the predicate PR 23017 added: capture-free, slot-only topic, no phasers, no fixtures,
no user infix; plus arity 1 and not `rw`):

- no per-item `frame_authoritative`/`frame_owned` clones (set once before the loop; the body cannot
  change them, since it binds no name),
- no write-back closure, `rw_cell`, `bound_topic` or readonly scope (a lean topic writes nothing back,
  which is already how the existing loop treats it),
- no seeds `Vec` built and dropped per item (the topic goes straight to `run_reuse_seeded`).

Control flow and errors take exactly the existing arms, in place: `next` (with its value), `last`
(with its value, setting `map_grep_last_depth`), `succeed`, and an error after `*consumed` has been
set to the failing item, so a resumed Seq continues after it (#12401). Nothing is handed back and
nothing runs twice. The two loops share those arms through one helper, so they cannot drift.

Expected: −1.5k to −2.5k Ir per two-item `.map`.

### B2. A capture-free WhateverCode literal passed to a built-in `.map` is built once per site

The compiler marks a `MakeLambda` whose closure is capture-free (`CompiledCode::capture_free_closure`,
no assumed arguments) and whose value is the sole positional argument of the `.map`/`.grep`/`.first`
`CallMethod`/`CallMethodMut` that immediately follows it. Nothing else can read that value: the
compiler sees the whole expression, and the lambda is not stored in a variable.

The receiver is evaluated before the argument, so at the marked `MakeLambda` it is on the stack
below. The VM reuses the site's cached closure only when, at that moment:

- the receiver's `DispatchShape` is a built-in `Array`, `List`, `Seq` or `Range` (a user class,
  a subclass, a `Supply`, a mixin are not),
- no user `^find_method` is active, nothing is wrapped (`has_any_wrap_chains`), and no user override
  or `augment` of the method is in force for that receiver (`native_lever_a_user_override_sym`,
  `call_skips_rows`, the same checks PR 23012's lane makes).

Otherwise it builds a fresh closure, as today. A built-in `.map` keeps the closure only inside its
`MapGrep` Seq, where no user code can reach it, so the receiving code cannot store, wrap, mix into,
or compare the closure. Debug builds assert on every reuse that the cached closure's env holds only
the WhateverCode marker. `MUTSU_MAP_PLAN_SHARE=off` turns the reuse off.

Expected: −2.5k to −3.5k Ir (the build and the drop).

### Dropped from the draft: B3 (`*.WHICH` reads its receiver from the slot)

B3 would have compiled a method call on a WhateverCode's readonly parameter to `CallMethod` on its
slot, so that `*.WHICH` binds no `$_`. Called user code can read the caller's `$_` in too many ways:

- `CALLER::`, `CALLERS::` and `CLIENT::` lookups;
- `callframe(...).my`;
- the `nqp::ctxcaller`, `nqp::getlexcaller` and `nqp::getlexdyn` family;
- `EVAL` of any of these, and `require` of a module that uses them.

That last way is the problem. Code compiled while the body runs can switch such a flag on in the
middle of the very call that then reads `$_`, so a program-wide "no `CALLER::` compiled" flag
cannot cover it, even when it is re-checked after each item. Binding `$_` lazily on first lookup
would cover it, but that is a change to `Env`, not to `.map`. `*.WHICH` keeps binding `$_` and gets
B1's and B2's savings only.

### Expected result

| repro | today | after B1 + B2 (estimate) |
| --- | --- | --- |
| slot-only body (`* ~ "x"`), overhead | 17.6k | 12-13k |
| `*.WHICH`, overhead | 20.4k | 16-17k |

At this box's ~6.3k Ir per µs that is ~1.9-2.1 µs for the slot-only shape and ~2.6 µs for `*.WHICH`.
That is close to the close condition, but does not meet it. Meeting it needs the Seq consumption
layers (~3.8k) out of the path: a consumer would have to pull a whole never-pulled `MapGrep` Seq
without `SeqBody::take`'s generations. That changes how a Seq records partial consumption on an
error, so it gets its own amendment, with the measurement from B1 and B2 in hand.

### Risks

- **B1** adds a second per-item loop. It is reachable only through the env-untouched predicate, and
  it shares the control and error arms with the existing loop through one helper.
- **B2** hands the same closure to two Seqs that are alive at the same time (`my $s = @a.map(* + 1);
  my $t = @a.map(* + 1)` in a loop). Both can only call it, and a capture-free closure holds no state
  (no captures, no `state`, no assumed arguments), so the two calls cannot interfere.

### Tests

Each new test is compared with rakudo:

- A side-effecting user `.Str` through `* ~ "x"` whose first item does `last`: the side effect
  happens once, and the result matches.
- A `die` inside a user `.Str` reached from `* ~ "x"`: the backtrace's line and file match the
  existing loop.
- A user class with its own `map` is passed `* + 1` twice and compares the two closures with `===`
  (False, as in rakudo). The same check with `augment` and `.wrap` on `Array.map`.
- A method that runs `EVAL 'CALLER::<$_>'` called from `*.foo`: it sees the element. This pins the
  reason B3 was dropped.
- Two live Seqs from one marked site, consumed in interleaved order.

### Alternatives considered

- **Fuse `.map(...).join` at compile time.** This would be faster still. But it changes when the
  callback runs, since Raku's `.map` is lazy until consumed, and the compiler would need a special
  case for each consumer.
- **Skip the package guard, unit switch and `fatal` for slot-only bodies** (the first draft). User
  code reached from operators can observe all three.
