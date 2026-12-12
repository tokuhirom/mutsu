# ADR-19505: Array and Hash elements stay lazily promoted to cells

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21123#issuecomment-7644524259)
- **Reassesses**: ADR-0036 option D, ADR-0040 option D, ADR-0045 option E (all deferred: "every
  element is a first-class `ContainerRef` cell"). Those ADRs' decisions stand.

## 1. Context

mutsu stores Array and Hash elements as plain `Value`s and promotes an element to a
`ContainerRef` cell only when it is handed out as an lvalue: a `:=` bind, `.VAR`, a `for` loop
over the aggregate (ADR-0045), an rw argument. Rakudo gives every element its own `Scalar`.
#19505 asks whether mutsu 1.0 should store a cell per element, as a soundness question, without
prescribing the answer.

### 1.1 Today's representation (`main` @ `2238f90e`)

- `ArrayData.items: Vec<Value>` and `HashData.map: ValueMap` (`src/value/mod.rs:2798`, `:2721`).
- `Value::array_slot_ref` (`src/value/value_methods_b.rs:320`) and `hash_slot_ref`
  (`src/value/hash_slot.rs:89`) swap a slot for a `ContainerRef(Gc<ContainerCell>)` in place,
  under the stripe lock. The cell inherits the element's type constraint, default and owner name.
  Reads decontainerize at `resolve_array_entry`/`resolve_hash_entry`.
- Hybrid flags already let one node answer both shapes: `storage_cells` (a hash whose values are
  all celled once `nqp::atkey` runs), `bare_slots` (nqp / `IterationBuffer` nodes), `initialized`
  (holes, ADR-0049).
- `List` vs `Array` is a property of the handle (`ArrayKind`), not of the node.

### 1.2 Correctness: no open gap is caused by lazy promotion

These container-identity cases agree with raku 2026.11 today:
- binding to a hole, then list-assigning;
- a bound element surviving `@a = …`, `unshift`, `splice`, `pop` and a `reverse` reassignment;
- the copy-on-write copy after a bind (`my @d = @c`);
- `@a[0].VAR`;
- `for @a <-> $x` and `for %h.values <-> $v`;
- pair snapshots, `@b := @a` aliasing, `\z = @a[0]`.

The differences found are elsewhere:

| repro | raku | mutsu | cause |
| --- | --- | --- | --- |
| `('a',).map(-> $k { $k })[0].VAR.^name` | `Scalar` | `Str` | a readonly parameter's container (#20099 / #20111), not element storage |
| `@n.map({ $_ })[0].VAR.^name` | `Scalar` | `Int` | the same Seq boundary |

The neighbouring open issues are store-routing or lowering problems that cells per element would
not fix: #20643 (`if`/`with` `<->`, `for … Z … <->`) and #20890 (a BagHash `.values` weight cell).
#17094, cited by #19505, closed on 2026-12-03; only its parameter-container case is left, and
that case is the first table row.

### 1.3 Cost of a cell per element

- `Value` is NaN-boxed, at most 8 bytes (assert at `src/value/mod.rs:4764`).
- A `ContainerCell` (`src/value/mod.rs:1214`) holds:
  - three `Mutex`es over Value-sized payloads, plus a fourth around the QuantHash weight;
  - a published `AtomicU64` and snapshot counters;
  - a readonly byte, a `OnceLock<Symbol>` name and three flags.

  A layout replica measures 120 B. Behind `Gc` (an `Arc` count pair plus the `GcHeader`) that
  is ~152 B, ~160 B after allocator rounding.
- So a cell per element costs **~168 B per element against 8 B today, about 20x**. Every element
  also adds an atomic refcount pair and collector candidate traffic.
- Access cost per element op (callgrind, JIT on, #19294's measurements):
  - read: +1,100 Ir for a plain element, +2,060 Ir for a celled one;
  - store: +2,660 Ir for a plain element, +2,970 Ir for a celled one.

  mutsu is already 5.5x (read) and 3.9x (store) behind on those benches.

## 2. Options

### A. Keep lazy promotion (recommended)

- Pro: no open correctness gap needs uniform cells (§1.2).
- Pro: no 20x memory and near-2x read cost on every element of every array.
- Con: two element states (plain and celled) remain, and readers must decontainerize. That is
  already centralised in the resolve helpers and the hybrid flags.

### B. A cell per element

- Pro: one element state, Rakudo's model verbatim.
- Con: §1.3's cost on every element, against an open perf campaign (#19294), for no fixed bug.
- Con: native arrays, `bare_slots` nodes and List-shared nodes would still need a non-cell path.
- Rejected under today's cell design. §3 gives the trigger.

### C. A slim cell first, then decide

Shrink `ContainerCell`: move its rare fields (QuantHash weight, default, constraint, owner name,
snapshot counters) behind one lazily allocated side box, so a plain cell is a value word plus a
lock word plus a side pointer (target ≤ 32 B before `Gc`).

- Pro: it helps today's promoted elements (every `for` loop variable, every rw argument and
  every bound element) whatever is decided about B.
- Pro: it is the precondition that would make B worth re-measuring.
- Con: a layout change to the cell type across its users. It is a perf project, not a
  representation decision.

## 3. Decision (proposed)

Keep lazy promotion (A), so ADR-0036/0040/0045 stand. Pursue C as a separate `todo:perf` item on
its own merits. Reopen B with a superseding ADR when **either** holds:

- an open correctness issue is shown to be rooted in lazy promotion itself, not in a Seq,
  parameter or writer path; or
- after C, a measurement shows that a slim cell per element costs less than today's promotion
  bookkeeping (stripe lock, re-celling, `deref_container`/`is_container_ref` checks: 730 and 405
  call sites) on the #19294 benches.

## 4. Implementation plan

No representation change follows from this ADR. Follow-ups:

1. File the `todo:perf` issue for option C. Close condition: `size_of::<ContainerCell>()` ≤ 32 B,
   with no bench regression and the cell-read row of #19294 improved.
2. The two `.VAR` rows in §1.2 belong to #20099 / #20111; nothing new to file.

Close #19505 when this ADR is decided.
