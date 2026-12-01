# ADR-18667: A store through a cell edits a held reference, never the cell's slot

- **Status**: Proposed (2026-12-02, awaiting the maintainer)
- Date: 2026-12-02
- Issue: [#18667](https://github.com/tokuhirom/mutsu/issues/18667) (ThreadSanitizer data
  races in `t/concurrency`)
- Supersedes: [ADR-0068](0068-cross-thread-container-writes-need-a-synchronized-store.md)'s
  write mechanism for celled roots (§7: `descend_container_ref` derives a raw pointer into the
  cell's slot and writes through it after releasing the cell's mutex). ADR-0068's stripes, their
  keys and the at-most-one-stripe rule are unchanged.
- Relates to: [ADR-8069](8069-shared-container-reads-without-a-contended-write.md) (D2: a
  displaced value is not freed while a reader can see it),
  [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md),
  [ADR-18637](18637-shared-array-reads-through-versioned-snapshots.md)

## 1. Context

A store into a container reached through a `:=`-bound `ContainerCell` (`%h<k>[$i] = v`,
`@a.push`, `%h<k>:delete`, ...) found the cell with `descend_container_ref`, took a raw pointer
to the cell's `slot`, released the cell's mutex, and edited the slot through the pointer while
holding only ADR-0068's stripe. `CellGuard::escape_slot` marked the cell so ADR-8069's
lock-free read stopped trusting it.

Readers of the slot take its **mutex**: another store's descent, `binding_chain_decision` and
the locked read paths. They do not exclude a writer that holds only the stripe. Two outcomes
were measured:

- `Value::with_repr_mut` vacates the word (`Nil`) for the length of an edit. A reader saw `Nil`,
  and ThreadSanitizer reported the pair 138-209 times on
  `t/concurrency/concurrent-nested-subscript-store.t`. When a plain store landed in that
  window, the write-back overwrote it, and debug builds aborted on the dropped node.
- Keeping the word in place during the edit (#19813) removed the race when the edit leaves the
  word unchanged. But when the edit re-seats the slot, it drops the old payload while the slot
  still shows its bits. A racing reader can then clone freed memory. The maintainer rejected that
  outcome even for unsynchronized programs (2026-12-02): **a racing read may see the old value or
  the new one, never freed memory.** That is the guarantee MoarVM gives through its tracing GC.

## 2. Decision

### D1. The slot of a cell is written only under the cell's mutex

No pointer into a cell's slot outlives the mutex guard it came from, once a second mutator
thread exists. This is `docs/security.md`'s raw-pointer rule, applied without the exception
ADR-0068 §7 made.

### D2. A store through a cell edits a held reference

`Interpreter::place_mut_from_root` (behind `place_root_mut`, `env_root_descended_mut` and the
deep-nested walk) returns a `value::PlaceMut`. For a celled root on a multi-threaded program,
that is a `CellEdit`:

1. it clones the slot's value under the mutex: the edit holds its own reference;
2. the store mutates the container through the shared node, as before. The node's count is
   at least two, so `gc_data_mut` writes in place, and ADR-0068's stripes still exclude other
   writers and live-node readers;
3. when the edit is dropped, a word that differs from the slot's (an autovivified, re-typed or
   re-seated container) is stored under the mutex. The displaced word is dropped after the
   mutex is released. An unchanged word is not written; the edit's reference is released.

A reader clones under the mutex, so it gets the old word or the new one, each with a reference
it then holds. Nothing it can reach is freed. ADR-18637's snapshots stay coherent because every
in-place write still bumps the node's version.

### D3. A single-threaded program keeps writing the slot in place

Before the first second mutator (`multi_mutator_threads_live`), nothing can read the slot
concurrently. The edit then writes the slot directly, with no refcount, so a uniquely held node
is still mutated by `Gc::make_mut` without a copy.

## 3. Alternatives

- **Keep the word in place, publish only the changed case under the mutex (#19813 plus a
  lock).** The edit drops the old payload before it publishes, so the stale bits are still
  visible in between. Rejected for the reason in §1.
- **Hold the cell's mutex across the whole store.** It is cheaper: no refcount pair. But element
  stores reach other cells (element containers, bound elements) while holding it. That nests cell
  mutexes in data-dependent order, which can deadlock, and a same-thread re-lock deadlocks. It is
  the same reason ADR-0068 keeps one stripe per thread.
- **Readers take the cell's stripe.** The racing reader is another store's descent, which must
  read the slot to find the node before it can take the (cell, node) pair. Under
  at-most-one-stripe it cannot take the cell stripe first and then the pair, so the stripe
  protocol would need a restructure. It still leaves a raw write racing any reader that already
  holds an unrelated stripe.
- **ADR-8069 D1/D2 in full:** an atomic slot word, a pinned load for every reader, swap-and-retire
  for every writer. It is the general form of this decision. D2 here is its escaped-writer half,
  without migrating every `cell.lock()` reader. It stays the direction for the read side.

## 4. Consequences

- A store through a cell on a multi-threaded program costs one refcount increment and decrement
  on the container node, plus one more mutex acquisition when it changes the word. Measured
  on the #8069 benchmarks and the full `BENCH_DET` set before this ADR is accepted.
- A closure that calls plain `Gc::make_mut` (not `gc_data_mut`) copies the node, because the
  count is at least two, and the copy is published as the new word. The audit found such calls
  only on paths that already copy or re-seat.
- A cell is no longer escaped after the second mutator exists, so ADR-8069's lock-free
  published read keeps working for it.
- `docs/security.md`'s raw-pointer rule holds for cell slots without exception.
