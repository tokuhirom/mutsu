# ADR-22594: A value is classified once per operation, not once per layer

- **Status**: Accepted (2026-12-18)
- **Date**: 2026-12-18
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22594](https://github.com/tokuhirom/mutsu/issues/22594)
- **Related**: [ADR-0005](0005-nanbox-representation-encoding.md) (the NaN-box encoding, unchanged
  here), [#8888](https://github.com/tokuhirom/mutsu/issues/8888) (`@a.elems`: 57 decodes, one
  instance of this), [#19644](https://github.com/tokuhirom/mutsu/issues/19644) (instruction
  footprint), [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application
  benchmarks)

## 1. Context

A `Value` is one 64-bit NaN-box word (ADR-0005). Its kind is the word's page (small Int, Num, or
one of 13 kind pages) plus 3 sub-kind bits. Turning the word into something a caller can match
on takes two steps:

1. `classify(bits)` (`crates/mutsu-core/src/value/nanbox/mod.rs`) splits Int / Num / `Kind`:
   about five instructions and two compare-and-branches.
2. `view_kind(kind, bits)` (`nanbox/peek.rs`, out of line) is a 100-arm `match` over `Kind` that
   builds a `ValueView<'_>`: a jump table, an indirect branch.

The caller then `match`es the `ValueView`, which is a second multi-way branch over a second enum.
Every `Value::is_*` predicate, every `value_type_name`, and every helper that starts with
`match v.view()` repeats both steps. There are 10,327 `.view()` sites in 1,727 files. A value
handed from a call site to dispatch, the binder, a type check, a store, `truthy` and `drop` is
classified again by each of them.

### Measured cost (#22594; main 1cad6ab9, profiling build, whole run under callgrind)

| script | total Ir | tag decode | refcount / drop | `view_kind` calls |
|---|---:|---:|---:|---:|
| Grid-graph-shortest-path | 185.1G | 14.9% | 5.2% | 420.9M |
| Find-clusters (seeded) | 91.4G | 15.9% | 3.8% | 307.4M |
| 1D-integrals | 44.0G | 13.3% | 4.0% | 98.0M |

"Tag decode" is the self cost of the `classify` / `KIND_PAGE_BASE` / `kind_from_u8` / `match kind`
lines of `nanbox/mod.rs` plus all of `peek.rs` and `peek_typed.rs`. The two hottest source lines of
the whole Grid-graph run are inside `classify` (`if page == INT_PAGE` 2.69%, the kind computation
2.10%). Grid-graph makes ~564k heap steps (rakudo's profile) and ~750 out-of-line `view_kind` calls
per step.

Branch simulation (Trie-creation, 100 words, mutsu vs rakupp 5.12): 1.49x the instructions but 2.6x
the wall time. Indirect branches are 495M vs 145M, and indirect mispredicts 167M (33.8%) vs 17M
(11.9%). `view_kind` alone is 20.6M of those mispredicts (12.3%), and `payload_op` and
`NanBox::from_repr` follow it. A kind test whose answer the caller already had is a jump table the
CPU keeps guessing wrong.

### Where the repeats come from

- **Negative probes that build a full view.** `Value::is_range` is `matches!(self.view(), Range |
  RangeExcl | ...)`. `is_match_instance` checks the lazy-Match tag, then builds a full view to look
  for `Instance` named `Match`. Smartmatch asks "is this a junction / regex / range / Match?" of
  every operand. On the hot paths the answer is almost always "no", and each "no" costs a decode,
  a jump table and a second match.
- **Layered helpers on `&Value`.** `multi_arg_type_keys_impl` (27.0M out-of-line decodes in
  Grid-graph), `self_instance_attrs` (14.6M), `attr_access_self` (11.3M), `accessor_lane_read`,
  `value_is_defined`, `Value::truthy`, `exec_set_local_op_store`, `itemize_scalar_store_value`,
  `memo_receiver_class` / `memo_receiver_key`: each receives the same value its caller just
  classified, and classifies it again.
- **One-kind questions asked through the general view.** `as_match_node`, `regex_closure_scope`
  and the `InstancePeek` family already test the tag directly, and they are cheap. The predicates
  above were written before `word_kind_in_mask` (`nanbox/mod.rs`) existed.

## 2. Decision

### D1. A kind question is answered from the word

Every `Value` predicate that asks whether a value is one kind or one of a fixed set of kinds
(`is_range`, `is_junction`, `is_nil`, `is_instance`, `is_match_instance`'s first test, the
smartmatch operand probes, `regex_closure_scope`-style accessors) answers with `word_kind_in_mask`
or a page compare on the raw word. It builds a `ValueView` only when it then needs the payload,
and only after the tag said yes. The masks are `const` sets built with `kind_mask(&[...])`, next to
`Kind` in `mutsu-core`, so a new sub-kind (another `Range*`, another itemized form) is added to one
set and every predicate picks it up.

A predicate that needs more than the kind (for example "an `Instance` whose class is `Match`") tests
the tag first and reads the class through the existing `InstancePeek`, which touches only the
instance header.

### D2. One decode, shared by the layers of an operation

Add `ValueClass` to `mutsu-core`: a `Copy` one-byte enum with Int, Num and every `Kind`, plus
grouping predicates (`is_container()`, `is_positional()`, `is_code()`, ...) that are range or mask
tests on it. `Value::class()` computes it with `classify` alone, with no jump table and no payload
guard.

The hot entry points take the class from their caller instead of decoding again:

- call sites → multi-dispatch keys (`multi_arg_type_keys_impl`, `plain_lane_arg_keys_into`) → the
  binder (`bind_function_args_values_inner`) → nominal type checks;
- method call sites → receiver memo (`memo_receiver_class`, `memo_receiver_key`) →
  `self_instance_attrs` / `attr_access_self` / `accessor_lane_read`;
- stores and reads (`exec_set_local_op_store`, `itemize_scalar_store_value`,
  `exec_get_local_op_inner`, `adopt_overlay_container`) → `truthy` / `value_is_defined`.

Each of these gets a `_classified(value, class)` form, and the `&Value` form becomes
`self._classified(v, v.class())`, so no caller has to change at once. A caller that already holds a
`ValueView` passes `ValueView::class()` (a `match` on the view's own discriminant, which the
compiler turns into a table lookup with no indirect branch).

The rule from then on: a function that receives a value its caller has just classified accepts the
class too. A function that only forwards a value does not classify it.

### D3. The general view takes the common kinds without the jump table

`NanBox::view` tests the most frequent kinds in the measured runs (Instance, Str, Array/List,
plain Hash, Sub, ContainerRef) with direct compares before it falls back to `view_kind`'s table.
That order is kept only if callgrind's branch simulation on the three runs shows fewer indirect
mispredicts and no more instructions. The candidate list is re-derived from `view_kind`'s
per-kind call counts, not fixed here.

### D4. Not decided here: kind-specialised sites

A call or store site that has only ever seen one kind could cache it and take a specialised path
behind one tag compare, as the loop kernels and the JIT already do for numeric locals. That is a
separate decision. It comes after D1–D3 are measured, and gets its own ADR if D1–D3 leave the
close condition unmet.

### Measurement and close condition

`scripts/nanbox-cost-split.py` (new, slice 1) reads a callgrind output file and prints the
tag-decode and refcount/drop shares with the line split used above. That makes the condition
reproducible.

The work is done when tag decode is **≤ 6% of instructions** on Grid-graph-shortest-path,
Find-clusters (seeded) and 1D-integrals, with no behaviour change. Each slice reports its effect on
those three runs. It also reports the Trie-creation branch simulation, whose indirect mispredict
count is the second signal.

### Slices

1. D1 for the predicates named above, plus the split script. Mechanical; each predicate keeps its
   signature.
2. D3, measured with branch simulation, and kept or dropped on the numbers.
3. D2 for the call → dispatch → binder → type-check path.
4. D2 for the method receiver path and the store → truthy/defined path.

Slices 3 and 4 add `_classified` forms beside the existing functions. They do not rewrite the
10,327 `.view()` sites. Other sites move when a profile names them.

## 3. Consequences

- The `ValueView` API stays as it is. A `.view()` that needs the payload is still right. What
  changes is that a "which kind is this" question no longer builds a view, and that the hot
  layers pass the answer down.
- `mutsu-core` grows one small public type (`ValueClass`) and a set of kind masks. `Kind` stays
  private to the NaN-box module. `ValueClass` is its public, `Copy` mirror, generated from the same
  list, so the two cannot drift (a test round-trips every kind).
- A hot function gains a second form (`_classified`). The cost is API surface. The gain is that the
  next layer cannot re-decode by accident on that path.
- Behaviour does not change. Every slice is a refactor of how a kind is asked, checked by the
  whole suite.

## 4. Alternatives considered

- **Mark `view_kind` `#[inline(always)]`.** It removes the call but copies a 100-arm table into
  every one of thousands of callers. That grows the instruction footprint #19644 is about, and the
  indirect branch stays.
- **Change the encoding so the type lives in the pointee's header** (as in MoarVM). Every
  pointer-kind question would become a memory load instead of a register test. ADR-0005 chose
  in-word tags so that Int/Num/kind tests need no load. The cost here is how often we ask, not what
  one question costs.
- **Rely on the JIT and loop kernels.** They already specialise numeric locals. The measured
  share is in the interpreter's call, attribute and store paths, which run outside them.
- **Convert all 10,327 `.view()` sites.** Too large, and it would also touch the many sites that
  need the payload anyway. Only the paths the profiles name move, and the predicates (D1) cover
  the rest of the negative probes in one place.

## 5. Open questions

- Whether `ValueClass` should also carry the instance class symbol for `Instance` words (a second
  byte-sized field read from the header). That would answer `memo_receiver_class` without another
  peek. Decide in slice 4, on the numbers.
- Whether the refcount/drop share (3.8–5.2%), which `payload_op`'s jump table also drives, gets
  the same treatment. It is not part of the close condition here.

## Amendment 1 (2026-12-18): what slices 1–3 measured, and a revised close condition

- **Status**: Accepted (2026-12-18)

### What the first slices showed

All numbers: reduced Grid-graph run (70x70 grid, `'5_5'` to `'65_65'`), profiling build, callgrind,
both binaries on the same `main`, shares by `scripts/nanbox-cost-split.py`.

| step | Ir | tag decode | `view_kind` calls |
|---|---:|---:|---:|
| base | 16.43G | 13.2% | 34.8M |
| D1 (PR #22630) + D2 parts 1–2 (PR #22648) | 16.17G (-1.6%) | 12.4% | 23.4M (-33%) |

D3 was measured and dropped (#22594 comment 7835761886): direct branches before the jump table cut
indirect mispredicts by 5.7M but added 17.1M conditional ones.

The close condition (tag decode ≤ 6%) is out of reach on this path, for a reason the line profile
makes plain. Of the 12.4%, `view_kind` itself is 1.8%. Most of the rest (7.85% of the run,
1.27G Ir) is the three lines of `classify` (`page == INT_PAGE`, the kind computation, the page
shift), inlined into 1,019 functions. Removing decodes caller by caller pays less each time: the top
10 functions hold 33% of that cost, the top 100 hold 77%, and 200 are needed for 91%. The first part
of D2 (15 functions) gave -1.4%, the second (12 functions) -0.2%.

`classify` is about four instructions and predicts well. Its cost is its count, and a large share of
the count is not "asking a kind twice": it is every `clone`, `drop`, `as_int` and `deref_container`
asking once. `payload_op` and the two `drop_glue` instances alone hold 16% of the `classify` cost.

### Option B: `ValueClass` carried through the opcode and stack layer

The coordinator asked for this to be costed before choosing. The idea: an opcode handler decodes a
value once and passes the class to everything it calls, so the 100–200 functions above stop
decoding.

- **Gain (estimate).** The handlers still decode once per value they pop: the stack holds words,
  not classes, and widening each stack slot with a class byte doubles stack traffic. What can go
  is the second and later decode inside the call tree. Taking the top 100 functions and assuming
  a third of their `classify` work is such a repeat gives 0.77 × 0.33 × 7.85% ≈ **2% of
  instructions**. Mispredicts barely move, since `classify` is compare-and-branch, not an indirect
  jump. On the three Anton runs this is ~2% of instructions, ~1–2% of wall time.
- **Cost.** A `_classified` form on 100–200 functions and their call sites: several thousand changed
  lines spread over the VM, binder, dispatch and attribute code, which other threads are rewriting
  at the same time.
- **Risk.** A class taken before a call can go stale. A `ContainerRef` whose contents change
  during the call, or a lazy Match forced in between, would leave the class describing a value the
  word no longer holds. Each such site needs proof that the value cannot change. A wrong one is a
  wrong-dispatch bug, not a slowdown. That is the "optimization correct only under an incomplete
  analysis" AGENTS.md ranks as a risk.

**Recommendation: do not do B.** About 2% for that size and that kind of risk is not worth it.

### Option C: clone without the kind jump table (rejected: unsound as first drafted)

`payload_op` is the other indirect branch on every heap value: 1.6% of instructions on its own,
21.2M indirect branches and 6.2M indirect mispredicts (8.8% of all) on the reduced run. The first
draft of this amendment proposed cloning every `Gc` kind by one untyped count increment, with no
`match kind`.

That does not hold up. A `Gc<T>` is an `Arc<GcBox<T>>`, and its count is the `Arc` strong count in
std's private `ArcInner`, not a field of `GcHeader`. Bumping it without `T` means either
`Arc::<GcBox<U>>::increment_strong_count` on a pointer from `Arc<GcBox<T>>::into_raw`, which
`Arc::from_raw`'s contract forbids when `U` and `T` differ in size, or writing at a fixed offset
into `ArcInner`, whose layout std does not promise. Both break the memory-safety boundary in
AGENTS.md, so C is not taken here.

The sound version would move the node's count into `GcHeader` and make `Gc` own its allocation
instead of wrapping an `Arc`. That rewrites `Gc::clone`/`drop`, `WeakGc`, `make_mut` and the
collector's count seeding (ADR-19599 territory). It is its own ADR if the refcount share is taken up
later. The other shape, direct branches for the hottest kinds ahead of the table, is the D3
experiment again, which lost on conditional mispredicts.

### Option A: a close condition that matches the cost

Replace the close condition "tag decode ≤ 6% on Grid-graph, Find-clusters (seeded) and
1D-integrals" with these three checks on the same runs:

1. `view_kind` calls at most half of the 12-18 base (34.8M → ≤ 17.4M on the reduced Grid-graph).
   Today: 23.4M.
2. No slice regresses instructions or indirect mispredicts on the three runs.

### Decision (proposed)

Take **A**, and take neither B nor C. Slice 3 (D2) continues only where a caller still asks
`view_kind` for a kind it could answer from the tag, until condition 1 holds. D4 (kind-specialised
sites) stays open as before. Moving the `Gc` count into `GcHeader` is left to a future ADR.
