# A Seq's first generation no longer needs its own allocations

A `Seq` body keeps the generations it reifies into in an append-only store, so
that a reader on one thread stays valid while another thread re-reifies. Until
now every Seq, including the large majority that only ever have one generation,
put that first generation behind its own `Arc` and grew a graveyard `Vec` for
it.

The first generation now sits inline in the store (ADR-22833 D3). The `Arc` and
the graveyard buffer are made only when a second generation arrives. Earlier
generations keep the same lifetime as before: they are freed only with the
Seq itself. This saves two allocations per short-lived Seq. On
`@a.map(*.WHICH).join` the gain is small (41.9k to 41.6k instructions per
call), because an Array receiver mostly collects eagerly.
