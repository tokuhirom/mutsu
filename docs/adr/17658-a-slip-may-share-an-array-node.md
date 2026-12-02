# ADR-17658: A Slip may share an `ArrayData` node (`IterationBuffer.Slip` without a copy)

- **Status**: Accepted (option B; maintainer, 2026-12-02)
- **Date**: 2026-12-02
- **Deciders**: tokuhirom, Claude
- **Issue**: [#17658](https://github.com/tokuhirom/mutsu/issues/17658)
- **Related**: [#12700](https://github.com/tokuhirom/mutsu/issues/12700) (IterationBuffer's
  two representations; untouched here), [#17942](https://github.com/tokuhirom/mutsu/pull/17942)
  (`.Seq` without a copy), ADR-0001 §7 (NaN-boxing)

## Decision

**Accepted: Option B.** A shared-storage Slip kind is added on the existing `Gc<ArrayData>`
NaN-box helpers, with no new `unsafe` block. The question as it was put:

**Should mutsu add a second, shared-storage representation of `Slip` (Option B, recommended),
replace the Slip representation wholesale (Option A), or keep `IterationBuffer.Slip` a copy?**

The maintainer should know before deciding that either option touches the NaN-boxing
encode/decode tables. Option B adds **no new `unsafe` block**. It adds one new `Kind` and
puts it in the existing arms that call the existing `pack_gc` / `gc_guard` / `gc_op` helpers,
next to the eight `Gc<ArrayData>` kinds already there (§4).

## 1. Context

Rakudo answers `IterationBuffer.Slip` with a `Slip` whose `$!reified` is the buffer itself
(`nqp::p6bindattrinvres(nqp::create(Slip), List, '$!reified', self)`). The call is O(1), and
a later `push` shows through:

```raku
my $ib := IterationBuffer.new; $ib.push($_) for 1..3;
my $s = $ib.Slip; $ib.push('z');
say $s.elems;    # raku 2026.11: 4    mutsu: 3
```

mutsu's `Slip` is `Value::Slip(Arc<Vec<Value>>, bool)`: NaN-boxed as `Kind::Slip` /
`Kind::SlipItemized` (`pack_arc`), read as `ValueView::Slip(ArcRef<'_, Vec<Value>>)`. A Slip
cannot point at a buffer's `Gc<ArrayData>` node, so
`src/builtins/method_table/collections/iteration_buffer.rs`'s `slip` copies the elements.

That copy is linear. Measured on a release build, 200 `.Slip` calls over a 100,000-element
buffer take 0.051 s in mutsu (≈ 0.25 ms per call, ≈ 2.5 ns per element) and 0.001 s in rakudo
(a 10-element buffer: 0.001 s / 0 s). The other buffer views already share the node:
- `.List` is `Value::Array(node, ArrayKind::List)`;
- `.Seq` is a lazy cursor over that List (#17942).

## 2. Options

### Option A: Slip's storage becomes `Gc<ArrayData>`

`Value::Slip` holds a `Gc<ArrayData>` like `Value::Array`. There is one representation, and
every Slip could share.

- Rewrites the Slip encode/decode/peek arms from `Arc` to `Gc` helpers, plus the GC tracing of
  slips (`trace_shared_slice` → the `ArrayData` tracer).
- Every `Value::slip(Vec)` construction, the common case (`|@a`, `slip(...)`, flattening map
  results), allocates a GC-tracked node instead of an `Arc`. That puts a hot, mostly
  short-lived allocation under the cycle collector.
- Changes `ValueView::Slip`'s payload type at all 392 match sites (195 files) at once.

### Option B (recommended): add a shared-storage Slip beside the `Arc` one

- A new kind, `Kind::SlipShared` (and `SlipSharedItemized` if the `$`-flag must survive),
  packs a `Gc<ArrayData>` exactly as the eight existing `Gc<ArrayData>` kinds do
  (`ArrayList` … `VmIterBuf`). The nanbox kind space has room: about 76 of the 104 slots are
  used.
- `ValueView::Slip` carries a small `SlipItems<'a>` enum, `Owned(ArcRef<'a, Vec<Value>>)` |
  `Shared(GcRef<'a, ArrayData>)`, with `Deref<Target = [Value]>`. Sites that iterate, index
  or take `len()` (nearly all of them) compile unchanged.
  - The two identity sites that compare slips with `Arc::ptr_eq` (`builtins_atomic.rs`,
    `smart_match.rs`) get a `SlipItems::same_storage`.
  - A site that rebuilds a Slip from the view gets `SlipItems::to_value`.
- Only `IterationBuffer.Slip` creates a `Shared` slip. Every other Slip keeps its `Arc`
  storage and cost.

### Option C: keep the copy

Leave `.Slip` O(n) and non-sharing, and record it in `docs/rakudo-divergences.md`. This is
the cheapest, but it keeps a known wrong answer and a complexity deficit against rakudo.

## 3. Recommendation

Option B. It fixes the wrong answer and the O(n) cost without moving every Slip onto the GC
heap. Its NaN-box change is an addition to an existing group of identical arms, not new
pointer handling.

## 4. Safety argument for Option B

**No new `unsafe` block.** The new kind is added to these existing arms only:

| Site | Existing group joined |
| --- | --- |
| `nanbox/encode.rs` | `pack_gc(kind, data)` |
| `nanbox/decode.rs` | `take_gc::<ArrayData>` |
| `nanbox/peek.rs` | `gc_guard::<ArrayData>` |
| `nanbox/mod.rs` `payload_op` | `Kind::ArrayList \| … \| Kind::VmIterBuf => gc_op::<ArrayData>` |

Each of those calls already sits inside an `unsafe` block whose `// SAFETY:` comment states
the invariant "the word was packed with exactly this kind → payload-type mapping". Adding a
kind that is packed by `pack_gc::<ArrayData>` and read back as `ArrayData` keeps that
invariant: encode and decode agree by construction, and the existing exhaustive round-trip
test in `nanbox/tests.rs` gets the new kind.

**GC tracing and lifetime.**
- A `Shared` slip holds a strong `Gc<ArrayData>` reference, counted and traced through
  `payload_op`'s `gc_op::<ArrayData>` arm like a `List` view of the same buffer. The node lives
  while either the buffer or any slip/List view holds it.
- The cycle collector sees the slip → node edge as it sees the List → node edge, so a buffer
  that contains its own slip is an ordinary collectable cycle.
- Nothing about collection is new: `IterationBuffer.List` already hands out exactly this kind
  of second strong reference to the node today.

**Mutation while a slip is alive.**
- The buffer mutates the node in place through the same editor `nqp::push` and the `.List`
  view already go through (`nqp_with_elems_mut` / `with_list_data_mut`).
- A `Shared` slip reads the node through a `GcRef` borrow, under exactly the rules a `List`
  over the buffer reads it today. So "the slip sees a later push" holds, with no new aliasing
  rule.
- Flattening a slip into a list copies its current elements at that moment, as rakudo's
  `Slip` iteration reads the buffer's elements when it runs.

**Threads.** A buffer shared across threads without synchronization races exactly as its
`.List` view does today (ADR-12814: an unsynchronized race on one container may crash only
the racing program, as on rakudo). This ADR adds no new shared state.

## 5. Consequences

- `IterationBuffer.Slip` becomes O(1) and observes later pushes (#17658's remaining item 1).
  Its `// Cost:` annotation drops the `Rakudo: O(1)` suffix.
- `ValueView::Slip`'s payload type changes, so pattern sites that name `ArcRef` change.
- Nothing changes for any Slip not made by `IterationBuffer.Slip`.

## 6. Open questions

- Whether a `Shared` slip should keep the `$`-itemization flag. That would take a second kind,
  `SlipSharedItemized`, as `Slip` / `SlipItemized` have today. The flag is observed only by
  `.raku`.
- Whether `Option A` becomes worthwhile later for other sharing Slip producers (for example a
  `List.Slip` that shares). No such producer is in scope now.
