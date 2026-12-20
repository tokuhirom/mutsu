# ADR-22833: A `.map` callback's inline plan is shared across the closures of one block

- **Status**: Proposed (2026-12-20)
- **Date**: 2026-12-20
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22833](https://github.com/tokuhirom/mutsu/issues/22833)

## 1. Context

`small-list.map(BLOCK).join` (or `.sum`, `.list`, a `for` over it) is everywhere in Raku code. A
deferred `.map` over a two-element array costs mutsu about 36k instructions more than making the
two calls by hand. On this box that is ~5.9 µs per `.map`, against ~2.1 µs for rakupp and
~1.7 µs for rakudo. #22833's close condition is at most 2x rakupp.

Two slices are in: PR 22837 (seq flags, `native_rw_map_body` memo, `ObjAt` attr map) and
PR 22881 (callback check in place, `===` same-word shortcut). After them the overhead has no
single lump. Callgrind on `@a.map(*.WHICH).join` minus the hand-written form, profiling build,
slope N=1000 vs 6000:

| Per `.map` | Ir | Where |
| --- | --- | --- |
| Inline loop plan, rebuilt for every Seq | ~3.2k | `inline_loop_plan` -> `build_inline_loop_plan`; ~2k of it is the capture walk (`mentions_name`, `droppable_subject`, `capture_wins_over_caller`) |
| The callback closure, built per evaluation of `*.WHICH` | ~5.6k + 1.5k drop | `exec_make_lambda_op` -> `build_closure`; `capture_closure_env` / `Env::layered_capture` 3.6k |
| Seq structure | ~4k | `SeqBody`, `SeqCore`, `Generation`, `SeqSource` Arcs built and dropped |
| Per-pull env work | ~3k | `bind_loop_topic`, `enter/leave_inline_loop_env`, `Tier::insert` with a map allocation |
| `.join` of two items | ~6k | `try_native_method` -> `join_items` |

The first row is pure waste. `InlineLoopPlan` lives in the Seq's own `MapGrepPlanSlot`, keyed by
the address of the callback's `SubData` (`plan.origin`). A loop that evaluates `@a.map({ ... })`
makes a new closure and a new Seq each time, so the plan is never found again, although the block
and its surroundings are the same every time.

What the plan holds splits in two:

- **Static, a function of the block's compiled code**: the compiled body and fns
  (`compile_loop_block_cached`, already cached by code), `param_syms`, `temporaries`,
  `keeps_outer_topic`, `immutable_topic`, `topic_unobservable`, `topic_slot`, `topic_env_free`,
  for a given `kind` and `lexically_in_routine`.
- **Per capture**: `captures` (which captured names the loop installs into the consuming frame,
  and whether each overwrites the caller's binding) and `block_authoritative`
  (`frame_authoritative_set` over the closure's `authoritative_captures` / `own_cell_captures`).
  These read the closure's captured `Env`: its keys, and for `overwrites` whether a value is a
  `ContainerRef`.

A closure's captured `Env` comes from `Env::layered_capture` (#9170): a small `own` map (probed
free variables, the narrow top tiers) plus shared layers, each an `Arc<CaptureSys>` memoized per
version of a wide tier's system names. Two closures made from one block in one frame, with no
declaration in between, get the same layer `Arc`s and `own` maps with the same keys.

## 2. Decision

### D1. The static half of the plan is cached on the block's compiled code

`InlineLoopPlan` is split into `InlineLoopStatic` (the static fields above) and the per-capture
part. `InlineLoopStatic` is memoized on the block's `CompiledCode` (the closure's `compiled_code`),
keyed by `(kind, lexically_in_routine)`. Its inputs never change after the code is built, so the
memo needs no invalidation. `topic_per_element`, which also depends on the source
(`slot.immutable_source`), stays computed per Seq as today.

### D2. The per-capture half is cached by the capture's shape

`layered_capture` and `filtered_flat_capture` record a **shape token** on the `Env` they return.
The token is a hash of the layer `Arc` pointers, each `own` key, and one bit per `own` value:
whether it is a `ContainerRef`. Building it costs O(own keys + layers). Both are what the capture
walk already visits, and `own` holds under 32 keys by construction. A capture built any other way
(`clone_env`, the reflective whole-env capture, an `EVAL` unit's capture) has no token.

The block's `CompiledCode` keeps a small most-recently-used cache, at most 4 entries:
`(kind, lexically_in_routine, shape token, authoritative-set key) -> Arc<captures>`. The
authoritative-set key is the closure's `authoritative_captures` / `own_cell_captures` sets, which
are per closure but almost always empty. An empty pair is one key; any other pair skips the cache.
`inline_loop_plan` assembles the plan from the D1 static half and the cached captures. On a miss,
or for a closure with no token, it walks the capture as today and fills the cache.

The plan also keeps `origin` as today, so a Seq's own slot still short-cuts every pull after the
first.

Why the token is enough: `captures` is computed from the capture's keys, the static
`free_var_syms` set and the `ContainerRef`-ness of each value (`capture_wins_over_caller`). A
shared layer is immutable once built (`CaptureSys::sys` is never written), so the same `Arc` means
the same keys and the same values. The `own` keys and their `ContainerRef` bits are in the token
directly. The walk never reads anything else from the capture.

### D3. Debug cross-check and a switch

- In a debug build every cache hit also builds the plan the old way and asserts the two are
  equal, field by field (`debug_assert!`, not `panic!`, per the panic-surface ratchet).
- `MUTSU_MAP_PLAN_SHARE=off` turns D1 and D2 off at runtime, read once per process.

### D4. Out of this ADR

- **Reusing the closure itself** (5.6k + 1.5k): a `*.WHICH` evaluated in a loop must still be a
  new object (`[===]` of three such closures is False in rakudo). Building it more cheaply
  (memoizing the `layered_capture` skeleton per creation site while the creating frame's tiers are
  unchanged) is a separate design. It needs a mutation counter on `Tier` that every write path
  honours, and that is where the risk sits. It gets its own ADR if D1 and D2 leave the issue short
  of its close condition.
- **Seq layout** (~4k): folding `SeqCore` / `Generation` into one allocation touches every Seq
  consumer. That is a separate change.

## 3. Expected gain

Per `.map` on the repro: the plan goes from ~3.2k to the token hash plus a cache probe, ~0.4k.
That is ~2.8k of ~48.6k per iteration (-6%), or ~8% of the `.map` overhead. On Anton's
1D-integrals the `.map` lines are ~5% of the run, so the effect there is under 0.5%. The value is
breadth: every `.map` / `.grep` / `.first` with a block evaluated more than once (a block inside
a loop, a method called repeatedly) pays the plan once per block instead of once per call. The
win grows with the block's capture: a block in a module that exports many names walks more keys
per build today.

This ADR alone does not meet #22833's close condition. D4's closure-creation work (~7k) and the
Seq layout (~4k) are the larger remaining items.

## 4. Risks

- **A stale cached plan** would bind or restore the wrong names around the callback body. That
  would be a wrong-answer bug that shows up only when two closures of one block see different
  captures under one token. D2 keys on everything the walk reads, the debug cross-check runs on
  every hit across the whole test suite, and the switch turns it off.
- **Memory**: at most 4 small entries per block that is used as an inline-loop callback.

## 5. Alternatives considered

- **Key the plan by the callback's `SubData` address** (today): misses for every new closure.
- **Cache the whole plan on the `CompiledCode` with no shape key**: wrong when one block is
  evaluated in two scopes with different visible names (a block in a routine called from two
  modules' frames that declare different lexicals).
- **Skip the plan for a body that mentions no outer name**: still needs the temporaries and topic
  analysis, which is the static half. D1 caches that half anyway.
