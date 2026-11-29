# A GC node keeps one reference count

Every clone and drop of a GC-managed value (`Array`, `Hash`, instances, cells) used to pay
two atomic read-modify-writes: one on the backing `Arc`'s count and one on a second,
GC-visible count kept in lockstep with it. Clones also paid a color store. The second count
existed because trial deletion decremented and restored it without touching the `Arc`.

`Gc<T>` now keeps only the `Arc`'s count (ADR-19599 D3, §7):

- A clone is one increment.
- A drop is one decrement. When other handles were live a moment before, it releases through
  `Arc::into_inner`, so the "was this the last handle" answer that runs the finalizer comes
  from the decrement itself.
- The header's count is now trial deletion's scratch count. The collector seeds it per
  collect, with the world stopped, as each node's count net of the collector's own handles.
- The collector upgrades its candidate entries only after stopping the world, so a running
  mutator never sees a collector handle as a sharer of a unique container.

Callgrind barely sees the change (an atomic RMW is one instruction), but it is visible in
wall-clock time. A same-VM interleaved A/B on an Intel Xeon 6975P-C (61 runs per side, JIT
on) measured these drops in the `@section` medians:

| benchmark | change |
|---|---:|
| `bench-class` | −2.35% |
| `bench-json-fast-encode` | −2.84% |
| `bench-json-fast` | −2.27% |
