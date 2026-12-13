# A container cell shrinks from ~128 to 32 bytes

Every promoted element, `for` variable and rw argument is a `ContainerCell`.
Each one carried these inline, about 128 bytes in all:

- an `of`-constraint lock;
- a QuantHash weight lock;
- an `is default` lock;
- snapshot counters;
- a name, a readonly code and three flags;
- a second atomic word next to `published`.

ADR-19505's option C (#21146) slims it to 32 bytes, pinned by a test: the
slot's mutex (16), the `published` word (8) and a meta word (8).

**Rare fields move behind a side box.** The constraint, QuantHash weight,
default and snapshot counters now live in one side box, allocated the first
time any of them is given a value. A census over the bench rows decided what
stays inline: every cell bench-array and bench-hash make (30,000 each) is
*named*. So the name, the readonly code and the flags share the box's word
while there is no box (`src/value/cell_meta.rs`), and naming a cell never
allocates. The inline bits move into the box when one is made, by a single
compare-exchange that racing updaters retry against.

**`bound` folds into `published`.** This follows ADR-8069's `bound`
amendment. The `published` word now holds the slot's bits whatever the
value's kind:

- A payload-free word is read back as a value only once a second mutator
  thread exists, as before.
- Any other bits are only compared. This is TRIR's "does the cell still hold
  this?" check.
- Before that latch, only a guard that wrote re-syncs the word, and an
  escaped slot stays marked.
- After the latch, every guard re-syncs. So a cell escaped before the second
  thread appeared is still published by its first locked access (#20098).

**A freeze bug surfaced.** The smaller cell exposed a latent bug.
`Pair.freeze` kept its mark as the cell's *address* in a process-wide set
that was never pruned. A cell allocated at a freed frozen cell's address came
out read-only, which happened often enough with 32-byte cells to fail
`pair-freeze-identity.t`. The mark is now a flag on the cell.

Paired callgrind A/B against `main` (release, both binaries at the same path):

| row | before Ir | after Ir |
| --- | ---: | ---: |
| bench-hash | 112,196,258 | 111,271,253 (-0.8%) |
| bench-hash+jit | 42,244,219 | 41,400,089 (-2.0%) |
| bench-json-fast-encode | 191,162,147 | 190,636,869 (-0.3%) |
| bench-threads | 832,173,300 | 833,721,525 (+0.2%) |
| bench-index-read, -store, threads-serial, array, ripemd | | within ±0.1% (jit and non-jit) |

Allocation counts are unchanged except bench-json-fast-encode
(109,234 → 109,414): those are the side boxes of its few constrained cells,
about three per encode.
