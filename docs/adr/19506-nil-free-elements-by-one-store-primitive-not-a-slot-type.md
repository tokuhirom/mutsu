# ADR-19506: Nil-free Array elements are kept by one store primitive, not by an element slot type

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21123#issuecomment-7644524259)
- **Reassesses**: ADR-0049 option E (deferred there, "not rejected"). ADR-0049's decision itself
  stands.

## 1. Context

ADR-0049 made `Nil` decay to the owning container's default at the element store, and stopped
`Nil` from being a hole sentinel. It deferred option E: making a stored `Nil` unrepresentable
through a distinct element-slot type in `ArrayData`. #19506 asks whether option E should now be
adopted, for maintainability and soundness, not because a behaviour is known broken.

### 1.1 What the code looks like today (`main` @ `2238f90e`)

- `ArrayData.items: Vec<Value>` (`src/value/mod.rs:2798`), private, but `ArrayData` derefs to
  `[Value]` both ways (`Deref`/`DerefMut`, `src/value/value_collections.rs:381-391`), so a writer
  can store through `node[i] = v` without naming the field. `items_mut()` has 71 uses, 18 files of
  them outside `src/value/`.
- The decay lives in `src/vm/vm_var_assign_nil_decay.rs` (`assign_store_nil_default`,
  `nested_store_nil_default`, `array_assign_nil_container_default`,
  `decay_nil_elements_for_var_assign`, `decay_nil_vec_elements`), plus `vm_data_ops.rs`,
  `runtime/element_nil_reset.rs` and `cell_nil_reset_value`: about 57 call sites in 27 files.
  Holes are told apart by `initialized` and `ArrayData::hole_at` (`src/value/array_holes.rs`).
- `ValueView::Array(` matches: 1,849 sites in 544 files (ADR-0049 counted ~1,215).

### 1.2 The invariant has leaked six times

Each of these was a writer that bypassed the decay helpers, found and fixed one at a time
(`news/`, git history): a chained subscript store, `state @s = Nil`, `%h is default` list
initialisation, alias / `is rw` parameter stores (2026-10), the `is rw` accessor and the slice
past the end (#21051, merged 2026-12-12), and, found during this reassessment, `Array.STORE`:

```raku
my @f = 1,2; @f.STORE((Nil,3)); say @f[0].raku;       # raku: Any     mutsu: Nil
my @g is default(7) = 1,2; @g.STORE((Nil,3)); say @g;  # raku: [7 3]   mutsu: [Nil 3]
```

(filed as #21121). The pattern is clear: the rule is right, but it is kept by convention at
~57 sites, and every new writer is a new chance to forget it.

### 1.3 What option E would and would not catch

A slot type with no `Nil` variant catches the "raw `Nil` stored" class at compile time (all six
leaks above). It does not catch "the wrong default applied" (the default is node or cell state),
and it does not cover hashes at all.

It also hits two blockers that did not exist in ADR-0049's estimate:

- Rakudo legitimately stores `Nil` in an element **by binding**: `@a[0] := Nil` reads `Nil` and
  `:exists` is `True` (mutsu matches). The slot type would need a "bound bare value" variant that
  can hold `Nil`, which re-admits the value the type was meant to exclude.
- List vs Array is a property of the **handle** (`ArrayKind` from `view()`), not of the node. One
  `ArrayData` can back a `List`, which legitimately holds `Nil`, and an `Array` at once. A node
  cannot be typed "no `Nil`" until List and Array storage are split.

## 2. Options

### A. Keep ADR-0049, enforce it with one store primitive and a ratchet (recommended)

Every write of a value into a real `Array` element goes through `ArrayData` methods that apply
the decay: `store_elem(i, v)`, `push_elem`, `extend_elems`, `splice_elems` (names to be settled
in slice 1), each taking the node's `default`/`value_type` from the node itself. `DerefMut` is
removed (reads keep `Deref`), and `items_mut()` becomes `pub(in crate::value)`. Bulk
constructors that build a node from already-decayed values keep a separate, clearly named
`from_decayed_vec` entry. Binding (`:=`) and nqp/`bare_slots` nodes use explicit raw entries
(`bind_elem_raw`), so the Rakudo-legal `Nil` bind stays possible and greppable.

A `make checks` ratchet (`check-array-writes`) bans `items_mut()` outside `src/value/` with a
shrinking baseline. It uses the per-file baseline pattern (one file per entry), so parallel PRs
don't conflict.

- Pro: catches the same class as option E (a raw `Nil` reaching a real element), and keeps both
  legitimate `Nil` forms.
- Pro: touches the writers (~18 files plus the `DerefMut` users), not the 1,849 readers.
- Pro: the ~57 decay call sites collapse into the primitive. The rule then has one home, like the
  shared primitives of ADR-0117/0118.
- Con: the `DerefMut` removal is a wide mechanical change (every `node[i] = v` and
  `node.iter_mut()`), and needs its own inventory.
- Con: it is enforced by a ratchet and visibility, not by the type system: a raw entry can still
  be misused, though it is now named and greppable.

### B. Adopt option E (a distinct element-slot type)

`items: Vec<Slot>` with `Slot::{Value(NonNilValue), Bound(Value), Hole}`.

- Pro: the invariant is a type fact.
- Con: the `Bound` variant needed for `@a[0] := Nil` re-admits `Nil`, so the guarantee holds only
  for the `Value` arm. A List-shared node cannot be typed until List/Array storage are split.
- Con: every one of the 1,849 match sites and every iterator over elements changes. A one-word
  enum tag per slot either grows each element past 8 bytes or needs NaN-box tag space.
- Rejected for now. §4 gives the trigger.

### C. Keep ADR-0049 as it is

- Pro: no work.
- Con: the six leaks show the cost, and the seventh is a matter of time. Rejected.

## 3. Decision (proposed): option A

ADR-0049 stays Accepted. Its store-time decay is now enforced structurally by the `ArrayData`
store primitive and the `check-array-writes` ratchet. Option E stays deferred, now with a stated
trigger (§4).

## 4. Revisit trigger for option E

Reopen option E with a superseding ADR when **either** holds:

- a raw-`Nil`-into-element escape appears **after** slice 3 below has landed (the primitive did
  not hold); or
- List and Array storage are split into distinct node types for another reason, which removes the
  handle-kind blocker of §1.3.

## 5. Implementation plan

1. **Primitive.** Add the `ArrayData` store methods with the decay inside; port the decay helpers
   of `vm_var_assign_nil_decay.rs` onto them (behaviour-neutral). Unit tests on the primitive:
   `Nil` into an untyped, typed and `is default` node; bound `Nil` through the raw entry; holes.
2. **Writers.** Move the 18 non-`value` files off `items_mut()` and add the ratchet
   (`scripts/check-array-writes.sh`, baseline directory). #21121's `STORE` fix lands here or before.
3. **`DerefMut`.** Inventory and remove it; reads keep `Deref`. The ratchet's baseline reaches
   zero.
4. Tests: ADR-0049 §4's pins stay green; `t/` gets one table-driven file over every Array
   writer (`push`, `unshift`, `append`, `splice`, `STORE`, list and slice assignment, `is rw`
   accessor, `state`, chained subscript) storing `Nil`, checked against raku's output.

Close #19506 when this ADR is decided. If option A is chosen, its slices are tracked by one
`todo:ticket` per slice.
