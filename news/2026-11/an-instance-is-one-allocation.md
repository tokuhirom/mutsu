# An object is one allocation: its attribute cell and slots live in its GC node

A user-class instance was four heap blocks: the `Gc<InstanceAttrs>` node, an
`Arc<RwLock<AttrMap>>` attribute cell, a `Vec` of declared slots, and an
`Arc<RwLock<InstanceSide>>` side state that almost no object uses. The cell was
an `Arc` only so that an alias node -- a view of the same object under another
class tag, made by `instance_sharing_cell` -- could share it. Every object also
locked a shard of the DESTROY dedup table at construction and again at death,
although only a rebuilt node ever shares an id.

ADR-19510 (Proposed) keeps the lock and the map inline in the node, holds up to
eight declared slots inline in a fixed-length `SlotBuf`, allocates the side
state on first use, and makes an alias node hold a strong `Gc` to the owning
node and forward to it. A node built with a freshly minted id stays out of the
DESTROY table; an alias never queues a DESTROY of its own, and the owner, which
it keeps alive, queues it once.

`P.new(x => .., y => .., z => ..)` now makes one allocation for the object
instead of four (13 to 10 `malloc` calls per loop iteration, the rest being
the named-argument pairs). Callgrind, `BENCH_DET=1`, before and after:

| benchmark | Ir | mallocs |
|---|---:|---:|
| bench-class | 415.0M -> 405.3M (-2.4%) | 121,401 -> 93,848 (-23%) |
| method-call | 230.4M -> 223.4M (-3.0%) | 113,621 -> 83,386 (-27%) |
| bench-ctor | 346.2M -> 346.8M (+0.2%) | 223,748 -> 219,950 (-1.7%) |

bench-ctor's class declares 21 attributes, past the inline capacity, so its
slots still take one block of their own.
