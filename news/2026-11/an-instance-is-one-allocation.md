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
the named-argument pairs), about 440 instructions less per construction (20,802
to 20,366 per loop iteration); an attribute read costs the same as before.
Callgrind, `BENCH_DET=1`, against the `main` the branch is based on:

| benchmark | Ir | mallocs |
|---|---:|---:|
| bench-class | 370.1M -> 363.1M (-1.9%) | 116,929 -> 89,759 (-23%) |
| method-call | 212.5M -> 208.4M (-1.9%) | 113,565 -> 83,394 (-27%) |
| bench-ctor | 280.1M -> 280.7M (+0.2%) | 211,057 -> 207,291 (-1.8%) |

bench-ctor's class declares 21 attributes, past the inline capacity, so its
slots still take one block of their own.
