# `Value` and the GC reach the worker pool through a scheduler trait

The promise path in `value/` submits a resolution's callbacks to the worker
pool and defers a late `await` behind the keeper's next yield. `gc::stw`
marks a blocking point, so a pooled worker frees its slot while it waits.
Both named `runtime::worker_pool` and `vm::vm_poll` directly, which made ten
upward edges from the lowest layers into the runtime (#10779).

ADR-10779 D5 prescribes the fix for exactly these edges: a narrow trait
defined below and implemented above. The new leaf module `scheduler_host`
declares the trait `SchedulerHost` with six methods:

- `submit`
- `keeper_mark`
- `defer_to_keeper`
- `defer_until_yield`
- `while_blocking`
- `poll_await`

The worker pool implements it (`runtime::worker_pool::host`) and registers
it once from `Interpreter::new`. A `KeeperMark` crosses the boundary as the
same worker-list `Arc`, type-erased, so marking a resolution copies
nothing. A blocking point is a closure the host runs between entering and
leaving the pool's blocked state.

`Value` and the GC now name no runtime scheduler code. The
`check-layer-deps` baseline drops from 32 upward references in 12 files to
22 in 8.
