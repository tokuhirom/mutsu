# ADR-19510: An instance is one allocation: the attribute cell and its slots live in the object's GC node

- **Status**: Accepted (maintainer decision 2026-11-29)
- **Deciders**: tokuhirom, Claude
- **Context**: [#19510](https://github.com/tokuhirom/mutsu/issues/19510) (carrier and
  measurements), [#19293](https://github.com/tokuhirom/mutsu/issues/19293) and
  [#19399](https://github.com/tokuhirom/mutsu/issues/19399) (the OO bench rows). Builds on
  [ADR-0121](0121-instance-attributes-live-in-per-class-slots.md) (per-class layouts and slots),
  [ADR-18356](18356-the-instance-cell-is-the-only-attribute-store.md) (the cell is the only
  attribute store) and [ADR-0089](0089-role-mixins-own-a-separate-attribute-cell.md) (a mixin's
  role cell). Constrained by [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md)
  (concurrency) and ADR-0001 §7 (the cycle collector is shipped and default on).

## 1. Context

### 1.1 What an object is made of

A user-class instance is `ValueRepr::Instance`, a NaN-boxed pointer to a `Gc<InstanceAttrs>`
node. Reaching an attribute walks three levels, and building the object allocates four times:

| # | allocation | what it holds | who needs it |
|---|---|---|---|
| 1 | the `Gc<InstanceAttrs>` node | class tag, id, flags | every object |
| 2 | `attributes: Arc<RwLock<AttrMap>>` | the lock and the map header | every object; shared with alias nodes |
| 3 | `AttrMap.slots: Vec<Option<Value>>` | the declared slots (ADR-0121 D2) | every object with a layout |
| 4 | `side: Arc<RwLock<InstanceSide>>` | user `WHICH` memo, RakuAST base, lazy attribute source, `Attribute.get_value` lazy-init bookkeeping | almost no object |

Two more costs ride on every object:

- **The DESTROY dedup table.** `InstanceAttrs::new` locks a shard of `live_instance_refcounts`
  and inserts the id, and `finalize_destroy` locks it again and removes it. The table exists
  because two nodes can carry one id: an alias node made by `InstanceAttrs::with_class` (a view
  of the same object under another class tag), and a legacy rebuild that calls
  `make_instance_with_id` with an id that already belongs to a live object. A freshly minted id
  belongs to exactly one node, and still pays both lock round trips.
- **Release.** Dropping the object drops the node, then the cell `Arc`, then the slot `Vec`,
  then the side `Arc`: four frees, each behind its own refcount.

rakudo's `P6opaque` is one allocation whose slots are laid out when the class is composed. An
untouched attribute stays null until its first read.

### 1.2 Why the cell was a separate `Arc`

The class tag lives in the node, not in the `Value` (the NaN-box word is a bare pointer).
`Value::instance_sharing_cell` with a class name that differs from the node's therefore has to
make a second node, and that node must reach the same attributes as the first one: so the
attribute cell, and the side state with it, were `Arc`s that both nodes clone. Every object
paid for a sharing that only alias nodes use.

## 2. Decision

### D1. The attribute cell lives inline in the object's node

`InstanceAttrs` holds its attribute store by value:

```rust
struct InstanceAttrs {
    class_name: AtomicU32,
    id: u64,
    /* flags */
    home: Home,
}
enum Home {
    Own(ObjectCore),          // the object itself
    Alias(Gc<InstanceAttrs>), // a view of another node, always an `Own` one
}
struct ObjectCore {
    attributes: RwLock<AttrMap>,
    side: OnceLock<Box<RwLock<InstanceSide>>>,
}
```

Every accessor resolves the cell through `home`: an `Own` node uses its own; an `Alias` node
forwards to the node it points at. The alias holds a strong `Gc`, so the object it views lives at
least as long as the alias. Object identity is unchanged: every alias still reaches the one cell.

### D2. Declared slots are an inline small vector

`AttrMap.slots` becomes a `SmallVec<[Option<Value>; N]>`. A class whose layout has at most `N`
declared attributes keeps them inside the node: with D1 and D3 the whole object is one
allocation. A wider class spills its slots to one heap block, which is still two allocations
fewer than today. `N` is chosen by measurement (a slot is one word); `Option<Value>` keeps the
NaN-box niche, so `None` (absent, ADR-0121 D2) costs nothing extra.

The slot count is still the class layout's (`ClassLayout::len`), fixed when the object is built.
The map API does not change, so no caller of `AttrMap` changes.

### D3. The side state is allocated on first use

`side` is a `OnceLock<Box<RwLock<InstanceSide>>>`, filled the first time something deposits a
`WHICH` memo or a RakuAST base, builds a lazy object, or takes `Attribute.get_value`'s lazy-init
path. Readers that find it empty answer as an empty side would (`None`, no lazy source). An
alias forwards to its owner's side, so a memo deposited through either view is seen by both.

### D4. A fresh id skips the DESTROY table; an alias never enters it

- An object built with an id minted for it (`Value::make_instance`, `next_instance_id`) is the
  only node with that id. It does not register in `live_instance_refcounts`.
- An alias node does not register either and never queues a DESTROY of its own. It keeps its
  owner alive, so the owner is always the last node of the object to die, and the owner queues
  the DESTROY, once.
- `make_instance_with_id` with a caller-supplied id may be rebuilding a live object, so it
  registers. The table then answers "is another node of this id alive" as it does today, with
  one change: a fresh node dying while a registered node of its id lives defers the DESTROY to
  the last registered node instead of firing. Firing one DESTROY per id, at the death of its last
  node, is what the table was for.
- Death of a fresh node in a program with no registered ids at all costs one relaxed load of a
  global count, not a lock.

### Concurrency (ADR-12814)

The lock stays where it was logically: one `RwLock` per object, now inline instead of behind an
`Arc`. Every read and write path takes the same lock as before, the deferred-write escape hatch
(`HELD_READ_CELLS` / `PENDING_CELL_WRITES`) keys on the same per-object cell address, and a
deferred write keeps the object alive by holding its `Gc` node instead of the cell `Arc`. No new
`unsafe` is introduced, and no `unsafe impl Send`/`Sync`: `RwLock`, `SmallVec<[Option<Value>; N]>`,
`OnceLock<Box<_>>` and `Gc<InstanceAttrs>` are `Send + Sync` on their own guarantees.

Lock-free slot reads (per-slot atomics, a seqlock) stay out of scope, as ADR-0121 §4 left them:
they change what a racing reader can observe and need their own ADR.

### GC tracing

An `Own` node traces its slots, its overflow map and its RakuAST base exactly as before. An
`Alias` node traces one edge, to its owner; its `drop_gc_edges` replaces that edge with an empty
placeholder owner, so it severs only its own edge and never clears an owner the collector may
still find live. (The shared-`Arc` design cleared the shared cell from either node.)

### Mixins, `but`, and MOP changes after creation

Nothing changes in what they do; only where the storage lives:

- `does` reblesses the node in place (the class tag is atomic) and seeds the role's
  attributes into the same map. An attribute outside the layout lands in the overflow map; a
  layout that grows grows the small vector, which spills to the heap past `N`.
- `but` copies the object, as before.
- ADR-0089's separate role cell for a `Mixin` value is untouched.
- An `augment` or a late role composition gives the class a new layout id (ADR-0121); objects
  built before keep their own layout and their own slot count.

### `is rw` cells and attribute aliasing

Unchanged. A slot promoted to a `ContainerRef` (a `:=` bind, an `is rw` accessor result, an
`is rw` argument) still holds that `ContainerRef` as its value; every alias of the attribute holds
the same `ContainerRef`, which lives in its own `Gc` node as before. Only the slot that points at
it moved.

### Lazy and absent slots

Unchanged in meaning. A declared slot is `None` until something stores into it, and the
per-slot pristine bits of ADR-0121 D4 still answer `nqp::attrinited`. A lazy attribute source
(`lazy_attrs.rs`) lives in the side state and materializes into the inline map on first access.

### DESTROY

`finalize_destroy` still runs once per node (the `finalized` flag), from `Trace::finalize` or
`Drop`. For a fresh-id `Own` node it skips the table (D4) and queues the DESTROY, with a clone of
the map, exactly as before. An `Alias` node never queues one.

## 3. Consequences

- A plain object is one allocation and one free, and reaching an attribute is one pointer hop
  fewer: node, then lock, then slot.
- The node grows by the inline slots (`N` words) and the inline lock. An object with fewer
  attributes than `N` carries unused words, which the allocations it no longer makes more than
  pay for.
- An alias node now costs one extra hop on every access through it. Aliases are made only by a
  rebless that changes the class tag through `instance_sharing_cell`, which is rare.
- A DESTROY of an object whose id was reused by a legacy rebuild fires once, at the death of its
  last node, never twice.

## 4. Rejected alternatives

- **A dynamically sized node (`Gc<InstanceAttrs<[Option<Value>]>>`), slots sized exactly by
  the layout.** It makes every class one allocation whatever its width, but `Gc<T>` and the
  NaN-box payload are thin pointers to sized types; a DST tail would need a fat pointer or a
  hand-rolled header with `unsafe` layout code at every access. The small vector reaches one
  allocation for the common width with no new `unsafe`.
- **Remove alias nodes: rebless the shared node in place for every `instance_sharing_cell`
  with a new class.** It would change what an existing alias of the object sees, which is a
  semantic change for the legacy call sites that rely on two views. Delegation keeps their
  behaviour and costs only the aliases.
- **Keep the `Arc` cell and allocate it lazily.** The cell is touched by the constructor of
  every object, so laziness saves nothing on the hot path.
- **Per-slot locks or atomics now.** See *Concurrency*: a separate decision.

## 5. Maintainer decisions (2026-11-29)

1. **Alias nodes delegate to their owner** (D1), rather than reblessing the shared node in
   place for every `instance_sharing_cell` with a new class tag.
2. **DESTROY fires once per id, at the death of its last node** (D4), and its `self` carries the
   owner node's class, not an alias's tag.
3. **`N` (`INLINE_SLOTS`) is 8.** No dynamically sized node and no `unsafe` layout code; a class
   wider than `N` keeps one slot block.

## 6. Open questions

- Whether the remaining per-read thread-local bookkeeping of `AttrReadGuard`
  (`HELD_READ_CELLS`) can go once every legacy write-back runs outside a read guard. Out of scope
  here.
