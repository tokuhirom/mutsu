# ADR-19760: An `Array` carries its unreified lazy tail; `@a = <lazy>` stores into the same `ArrayData`

- **Status**: Proposed (2026-12-03, awaiting the maintainer's decision)
- **Issue**: [#19760](https://github.com/tokuhirom/mutsu/issues/19760)
- **Related**: [ADR-0034](0034-seq-reification-is-in-place-and-distinct-from-consumption.md),
  [ADR-0119](0119-seq-sources-pulled-a-prefix-at-a-time.md),
  [ADR-12529](12529-frames-resolve-names-through-the-static-link.md) §2.1,
  [ADR-19693](19693-rw-argument-binds-the-callers-container.md) (closure freeze of a captured `@`
  variable), #19758 (`array_inplace_reassign`, the eager in-place STORE)

## 1. Context

In rakudo an `Array` is one object: a `$!reified` buffer plus a `$!todo` reifier. `@a = 1..*`
calls `STORE` on that same object, which empties the buffer and installs a new reifier. The
container's identity never changes.

In mutsu a lazy array is a different value. `@a = 1..*` and `@a = lazy …` replace the slot's
`ArrayData` with a `ValueView::LazyList` (built by `lazy_array_from_seq` /
`lazy_list_over_user_iterator`, `src/vm/vm_user_iterator_lazy.rs`). The eager in-place STORE of
#19758 (`array_inplace_reassign`, `src/vm/vm_var_assign_ops.rs`) applies only when both the old
and the new value are `ValueView::Array`, so a lazy assignment swaps the value.

### 1.1 What this gets wrong

Measured against rakudo 2026.11 in P11's note on #19760:

- **Identity is lost.** `@a.WHICH` changes across `@a = 1..*` and reads `Seq|…` / `ArraySeq…`.
  Anything keyed by identity follows: `=:=` on the container, an array kept in a `SetHash` or used
  as a hash key.
- **Internally, a captured `@` variable cannot be frozen.** ADR-12529 §2.1 and ADR-19693 stage 3
  want a closure to capture an `@` slot's `ArrayData` once. A lazy assignment would leave the
  frozen array stale, because the variable now names a different value. This is the larger cost:
  it blocks a planned step of the static-link work.

Behaviour through the variable already matches rakudo: `.is-lazy`, indexing, element assignment,
`:=` aliases, a dying `.elems`. The fix must keep all of that.

### 1.2 The layering constraint

Pulling a lazy source runs user code: a `gather` body, a `map` callback, a sequence generator.
That needs the interpreter. `ArrayData` lives in the value layer, which must not name
`crate::runtime` / `vm` (AGENTS.md, `make check-layer-deps`). So a value-layer accessor cannot
reify on demand, the way rakudo's `AT-POS` does.

## 2. Decision

**D1. `ArrayData` gains an optional unreified tail.**

```rust
/// The lazy source the elements after `items` still come from (rakudo's `$!todo`).
lazy_tail: Option<Box<LazyTail>>,

pub(crate) struct LazyTail {
    source: Gc<LazyList>,  // the existing lazy source: gather, map pipe, sequence, range
    pulled: usize,         // how many of the source's elements are already in `items`
}
```

The field is a boxed `Option`, which adds 8 bytes; the `ArrayData` size pin in `which_id.rs` goes
from 216 to 224. `items` stays the reified prefix. `LazyList` keeps its own `cache` and
`generation_state`, so a sequence generator still extends from its true history after `@a[i] = v`
overwrote a reified slot. This is the separation `restore_lazy_array_slot` maintains today, moved
to where it belongs.

**D2. Reification happens at the VM layer, at one primitive.**

- `Interpreter::reify_array_to(&mut ArrayData, n)` and `reify_array_all` (in `src/vm/`) pull from
  the tail into `items`.
- **Value layer.** A value-layer reader sees only the reified prefix and the predicate
  `ArrayData::is_lazy()`. A reader that would need the whole array (length, full iteration,
  stringification) treats a lazy tail as rakudo treats a lazy array: it reports laziness (`.elems`
  dies "Cannot .elems a lazy list") instead of answering from the prefix. That is what the
  `LazyList` arms do today.
- **VM layer.** A reader that needs an element past the prefix calls the primitive first:
  indexing, a slice, `.head(n)`, iteration in `for`, element assignment beyond the prefix, `push`
  (which fails "Cannot push to a lazy list" as rakudo does).

**D3. `@a = <lazy>` is the in-place STORE.**

- The `@`-slot assignment paths store into the slot's existing `ArrayData` and keep its
  `which_id`. Those paths are the `SetLocal` array coercion's Range path,
  `array_inplace_reassign`, and `my @a = …` initialisation.
- The store clears `items` (keeping the declared type, `default` and shape, as the eager STORE of
  #19758 does) and sets `lazy_tail`.
- An `@` container never holds a `ValueView::LazyList` value. A debug assertion at the slot-write
  chokepoint enforces this.

**D4. `ValueView::LazyList` stays for `Seq` and `List` values.**

Only the `@`-container case moves into `ArrayData`. `(1..*).map(…)`, a `gather` in value position
and `lazy` in a `$` variable stay `LazyList` values, with the semantics ADR-0034 and ADR-0119
define.

## 3. Staging

Each stage is a green PR.

1. **S1, the field and the primitive.** Add `lazy_tail`, `LazyTail`, `is_lazy()`, `reify_array_to`
   and `reify_array_all`, and update the size pin. Nothing sets the field yet, so behaviour is
   unchanged.
2. **S2, the store.** `@a = <lazy>` and `my @a = <lazy>` store into the slot's `ArrayData` with a
   tail (D3). Migrate the readers the `@` path reaches to D2: indexing, slices, iteration,
   element assignment, `push`, `.is-lazy`, `.elems`, `.WHICH`, `.raku`/`.gist`. Turn on the
   debug assertion.
   - Pins: the issue's repro (`.WHICH` stable, `Array|`); every row of P11's behaviour table; a
     generator extended after `@a[i] = v` (the `generation_state` case); `:=` aliases; a closure
     reading the array after a lazy reassignment.
3. **S3, retire the special cases.** Retire `restore_lazy_array_slot` and the array-specific
   arms in the `LazyList` readers that existed only because an `@` slot could hold a `LazyList`.
   Of the 349 `ValueView::LazyList` match arms in 159 files, only those reached through an `@`
   slot move; the `Seq` arms stay.
4. **S4, the unblocked step.** ADR-19693 stage 3 / ADR-12529 §2.1 may then freeze a captured `@`
   slot. That is their work, not this ADR's.

## 4. Consequences

- **Gains.**
  - `@a`'s identity survives every assignment, lazy or eager, as in rakudo.
  - The `@`-container representation becomes one type, so array code no longer needs a
    `LazyList` special case.
  - The ADR-19693 / ADR-12529 closure freeze is unblocked.
- **Costs.**
  - Every VM-layer element read past the prefix pays one predictable branch
    (`lazy_tail.is_none()`). A reader inside the prefix pays nothing extra.
  - `ArrayData` grows by 8 bytes.
- **Risk.** A reader missed in S2 answers from the prefix instead of reifying: a silent short
  array. The debug assertion catches only the slot-write side. S2 must therefore list the `@`-path
  readers it migrated, and its tests must cover each one. A missed reader is a wrong answer that
  roast and `t/` would see deterministically, not a flaky test.

## 5. Alternatives considered

- **Transplant the identity onto the `LazyList`.** Give the `LazyList` value the old
  `ArrayData`'s `which_id` and make `.WHICH` of a `LazyList` held in an `@` slot report `Array|`.
  This fixes the observable `.WHICH` cheaply, but the slot still changes value, so it does not
  unblock the closure freeze (§1.1), and it adds one more `LazyList`-in-`@`-slot special case.
  Rejected as a band-aid.
- **Reify eagerly on assignment.** Impossible for `1..*` and other infinite sources, and wrong for
  a `gather` whose side effects must run on demand.
- **Let the value layer reify through a trait object** that the VM installs (`ReifyHook`). This
  keeps every reader in the value layer, but it hides a call into user code behind an innocent
  accessor, which can re-enter the interpreter while the caller holds a borrow of the
  `ArrayData`. Rejected for now. D2's explicit VM-layer primitive keeps that re-entry visible at
  each call site.
