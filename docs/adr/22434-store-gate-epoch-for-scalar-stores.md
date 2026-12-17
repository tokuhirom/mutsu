# ADR-22434: A store-gate epoch lets a JIT scalar store skip its per-store guard list

- **Status**: Rejected (2026-12-17, tokuhirom): not implemented. A prototype that dropped every guard this ADR folds saved ~130 of ~2,550 instructions per iteration of the target loop (~5%, ~4% after the memo's own cost), too little for the risk of a writer that misses its epoch bump (§3.1). The earlier -23% prototype removed the store work itself, not only these guards.
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22434](https://github.com/tokuhirom/mutsu/issues/22434), for
  [#14633](https://github.com/tokuhirom/mutsu/issues/14633) (#8880, #8888)
- **Related**:
  - [ADR-19537](19537-jit-specialized-method-calls-and-construction.md) §D2a: the
    specialization-gate epoch (`src/spec_gate.rs`). This ADR copies its contract into a second,
    separate word.
  - [ADR-0004](0004-jit-strategy.md) J4d: the Tier B inline local read and its spoiler counter
    (`vm_jit::LOCAL_READ_SPOILERS`), the read-side analogue of this decision.
  - [ADR-18357](18357-latch-guarded-narrow-ops-for-native-int-and-plain-str.md): the narrow native-int step, whose per-step checks this ADR
    memoizes.
  - [ADR-8819](8819-loop-driving-and-dispatch-cost-outside-kernels.md) D3: readonly-check
    elision for plain local stores. This ADR covers the same check by a run-time memo instead of a
    compile-time scan, so D3's completeness worry does not arise.
  - [ADR-0097](0097-a-binding-descriptor-addressed-by-slot.md) §15: the env/slot invariant.

## 1. Context

### 1.1 Where #14633's rows stand

#14633 asks for `$t = $o.m()` and `$t = @a.elems` in a `while` loop at ≤10x rakudo. On
2026-12-17, after #22431 and #22432, the release rows are 71 ns and 87 ns. Rakudo is 5.8 ns and
7.7 ns (N = 10M vs 30M), so the rows are 12.2x and 11.3x. The goal is ~58 ns and ~77 ns.

A loop body that holds a call is declined by the loop kernel (ADR-19288) and runs in the Tier A/B
JIT body. Per iteration (callgrind slope, profiling build):

| | `$o.m()` loop | `@a.elems` loop |
| --- | ---: | ---: |
| total | 1,544 Ir | 1,720 Ir |
| the call | ~640 | ~770 |
| `$t = v` (`CheckReadOnly` + lean `SetLocal`) | ~310 | ~310 |
| `$i = $i + 1` (#22431's fused shim) | ~300 | ~300 |
| loop driver, safepoint, JIT body | ~250 | ~250 |

### 1.2 The two stores are mostly guards

Each store writes one word. Around it, every execution re-asks the same list:

- `read_only_check_clear` (~48 Ir): readonly binding cells, the readonly registry, sigilless
  readonly keys, the frame's light sigilless verdicts;
- `metadata_clear_except_type_impl` (~120 Ir): pending store flags, bound-slice and decont-holder
  tags, pending alias binds, bind pairs, the slot's sigilless readonly marker and alias meta (env
  probes behind possibility bits), an atomic name, `use fatal`;
- the overlay cell probe (~33 Ir, `overlay_get_sym`);
- `mirrors_all_params`, and for the int update `native_int_step_slot` and `user_infix_override`.

A throwaway build that skipped these on the two loops (not correct, for measurement only) ran
`$t = $o.m()` at 1,193 Ir/iter (−23%) and `$t = @a.elems` at 1,331 (−23%). Scaled to the release
rows that is ~55 ns and ~67 ns: 9.4x and 8.7x. Nothing else on these rows is that large and
concentrated. The call paths are spread across many 20-80 Ir items, and nibbling them gains 2-5%
each (#22432 was the largest such item).

Almost every term in the list is a **monotonic fact about the program** ("has any env ever held
key K", "has an atomic variable named N been declared"). It does not change between two iterations
of a steady loop. Asking it on every store is what costs.

## 2. Decision

### D1. A separate store-gate epoch

Add a second process-wide word, `STORE_GATE_EPOCH`, with the contract of `spec_gate`
(ADR-19537 §D2a):

- every transition of a folded latch from *clear* to *set* calls `note_store_gate_change()`
  **after** the latch is set (`Release`);
- a memo reads the epoch **first** (`Acquire`), then evaluates the guards, and keeps the epoch
  only if all of them were clear;
- a later execution with `epoch == kept` (`Relaxed`) knows every folded latch is still clear.

It is a separate word, not `spec_gate`, so a store-side writer cannot knock the method-site arms
off their fast path, and the reverse.

### D2. What is folded, and what stays per execution

Folded: only facts that are global and monotonic, or that are made global and monotonic by
asking their existing possibility bit instead of a per-frame lookup:

| guard today | folded form (memo eligible only when clear) | writer that bumps |
| --- | --- | --- |
| sigilless readonly marker of the slot (`slot_has_sigilless_readonly_marker`, env probe) | `sigilless_readonly_key_possible_for(sym)` clear | the key writer in `env.rs` |
| sigilless alias meta (`slot_has_sigilless_meta`, env probe) | `alias_key_possible(sym)` clear | `sigilless_alias_index::note_alias_key` |
| bind pair source (`slot_is_bind_pair_source`) | no bind pair ever registered | the two `local_bind_pairs.push` sites |
| atomic name (`atomic_name_possible`) | latch clear | `mark_atomic_var_seen` |
| readonly registry (`is_readonly_sym`), readonly binding cells, sigilless readonly keys | their existing latches clear | `mark_readonly`, the cell and key writers |
| `mirrors_all_params` (`NON_EVAL_REFLECTIVE_SEEN`) | latch clear | its setter |
| `user_infix_override` (int update only) | no user infix declared | `USER_INFIX_DECLS` setter |
| `native_int_step_slot`, `lean_readonly_term_named` | static facts of the compiled chunk | none needed (they cannot change) |
| overlay cell probe | see §5 Q1 | — |

Not folded, because they are not monotonic: `pending_alias_bind_names` (a queue that empties
again) and `lexical_fatal_mode` (set and reset per lexical scope and `EVAL`). Both stay per
execution; each is one load.

A per-frame lookup is replaced by its global possibility bit, which can only make the memo
decline more often, never hold wrongly. A memo computed in one frame says nothing about another
frame's env, so only facts that hold for every frame may enter it.

Kept per execution (a few loads and tag tests): the slot word's tag (a plain scalar or `Int`
slot, not a cell, bound slice or decont holder), the incoming value's tag, the statement's
pending store flags (`mark_ctx`), the frame's own light sigilless verdict word,
`pending_alias_bind_names.is_empty()`, `lexical_fatal_mode`, and `i64` overflow for the int
update.

**One setter per latch.** Each folded latch becomes a `StoreGateLatch` (a wrapper around the
existing atomic flag or bitset) whose only setter bumps the epoch. The raw atomic is private to
the wrapper, so a new writer of an existing latch cannot skip the bump: there is no other way to
set it. The guard functions (`metadata_lanes_clear_impl`, `read_only_check_clear_sym`) are split
into a `folded` half that reads only `StoreGateLatch`es and static facts, and a `per_execution`
half. A new lane must be written into one of the two halves, which is the place a reviewer
looks.

### D3. Per-site memos at the JIT store sites

The JIT allocates one `AtomicU64` memo per store site it compiles: the lean `SetLocal` (with
the `CheckReadOnly` before it) and #22431's fused int update. The shim then:

1. compares the memo with `STORE_GATE_EPOCH`. On a match it runs the per-execution checks and
   the store;
2. on a mismatch it runs today's full guard list. If every guard is clear and every folded latch
   in D2 is clear, it stores the epoch it read first. Otherwise it leaves the memo stale and takes
   today's path.

The interpreter (JIT off) keeps today's path. The memo is a cache of an answer the full path
gives, so a stale or racing memo can only send a store to the full path.

### D4. A debug cross-check

In debug builds, every memo hit also evaluates today's full guard list and asserts that it would
have taken the lean path. `t/` and roast then check D2's table on every store they run. This
is the same safety net as the `GetLocal` fast path's ADR-0097 §15 assertion.

## 3. Cost and benefit

- **Gain.** Expected ~300 of the ~350 Ir the guards cost on #14633's rows, so ~9.6x and ~8.8x.
  The same applies to every plain scalar store and every `$i = $i + k` in any JIT'd loop body
  (parsers, I/O loops, object loops), not only to these rows.
- **Cost.** One memo word per compiled store site, one `fetch_add` per latch transition (rare,
  start-up dominated), and the writers in D2's table.
- **Maintenance.** Adding a new *writer* of an existing latch costs nothing: it calls the
  latch's setter, which bumps. Adding a new *guard lane* to the store path means choosing the
  `folded` or `per_execution` half, and a folded lane must be a `StoreGateLatch`. That is one
  extra decision per new lane, which has happened about once a quarter.
- **Downside.** A program that keeps setting a folded latch (for example a `:=` to a new name on
  every iteration) bumps the epoch every time. Its stores then miss the memo and pay today's cost
  plus one compare. That is no regression, only no gain. A missed writer would be a correctness
  bug. D4 is the guard against that, and D2's table is the list to review.

### 3.1 If a writer is missed

In a release build a missed bump is **silent**: the memo stays valid after the latch went set,
and the store skips a guard it needed. Depending on the guard the program then sees a wrong
value or a missing error, for example a store into a sigilless readonly term that should die,
or a `:=` alias partner that is not updated. Nothing in release detects it.

Three things keep that from happening:

- `StoreGateLatch` (D2) makes the bump part of the only setter, so an existing latch cannot be
  set without it.
- D4's debug cross-check re-runs the full guard list on every memo hit, so a missed fold shows as
  an assertion in t/ and roast, on any store they run, not only in the S1 cases.
- The residual risk is a **new guard lane** written into the `folded` half without being a
  `StoreGateLatch`. The wrapper type makes that visible in review, and D4 catches it on the
  first test that sets the new lane after a loop warmed the memo. In the last three months the
  lane list of these two functions changed once.

### 3.2 Which kinds of write move the epoch

The memo covers the guards of a store. It is not a cache of the variable's value, so a write
that goes around the memoized site needs no bump unless it sets a folded latch.

- **`:=` bind** (scalar, sigilless, element): sets `note_alias_key`, a bind pair or a pending
  alias bind. The first two bump; the third is per execution. A bind that puts a cell or decont
  holder in the slot also fails the per-execution slot tag test.
- **`temp` / `let`**: save the value and write it back on scope exit through the slot. They set no
  folded latch, so they do not bump and do not need to. S1 adds a case that runs a memoized loop
  inside a `temp` scope and checks the restored value.
- **Closures**: a captured variable's slot holds a cell (`ContainerRef`), and the per-execution
  tag test sends such a store to today's path. A closure's own write goes through the cell, not
  through the memoized site.
- **`start` / `Promise` / threads**: a variable shared with another thread is a cell, so the
  same tag test applies. A latch set on another thread is seen through the Release / Acquire
  pair of D1. The remaining window, a store that races a `:=` on another thread, is the window
  today's relaxed latch loads already have (as for `spec_gate`, ADR-12814).
- **`readonly` traits, `is rw` parameters, `constant`**: set `mark_readonly` or the readonly
  binding cell latch, which bump.

## 4. Stages

- **S1.** The epoch word, the writers of D2's table, and D4's cross-check, with no consumer yet.
  Each writer gets a t/ case that flips its latch after a memoized loop has run, and checks that
  the next store takes the full path (correct answer, JIT on and off).
- **S2.** The memo at the lean `SetLocal` (+ `CheckReadOnly`) and at the fused int update.
  Measure both #14633 rows in release and in callgrind, and run `bench-det` (no row worse than
  +2%).
- **S3 (only if the rows are still above 10x).** Emit the per-execution checks and the store
  inline in Cranelift, as Tier B does for `GetLocal`, so the memo hit needs no shim call.

## 5. Open questions

- **Q1. The overlay probe.** ADR-0097 §15 says an overlay cell is always installed into the slot
  too, and the `GetLocal` fast path already relies on that. The slow store path still mentions
  adopting an overlay cell for a Stash `BIND-KEY` binding (List::Utils' `permute`). S1 either
  shows that case installs the slot too, in which case the probe is dropped under §15, or makes
  its writer a D2 bumper.
- **Q2. Threads.** The epoch and memos are process-wide, and a racing set on another thread is
  seen on the next comparison, as with `spec_gate` (ADR-12814 semantics). Per-interpreter latches
  such as `use fatal` are folded conservatively: a set in any interpreter bumps the shared word.

## 6. Alternatives considered

- **Keep nibbling the guards one by one.** Each removes 10-50 Ir behind its own new latch. That is
  the same writers' work, spread across a dozen bespoke flags, for less gain.
- **Fold into `spec_gate`.** One word fewer, but a `:=` in a loop would then also disable every
  method-site arm in the process.
- **ADR-8819 D3 (compile-time readonly elision).** It removes only `CheckReadOnly` (~48 Ir), and
  needs a complete scan of every binding form. D3 was left optional for that reason.
- **Do nothing.** The rows stay at ~12x and ~11x, and #14633 stays open.
