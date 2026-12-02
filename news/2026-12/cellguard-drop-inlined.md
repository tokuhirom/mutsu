# A cell store's guard is dropped inline

Every store through a container cell takes a `CellGuard` and drops it when
the store is done. The drop is tiny. While no second thread can mutate the
cell, it is one relaxed atomic load before the lock is released.

It carried no inline hint, so whether a caller in another codegen unit
inlined it depended on how the crate happened to be split into units. A
parser-only change (#19860) moved it, and with it a store-heavy benchmark,
by about one percent: the drop went from 112k to 448k instructions of
out-of-line calls on `bench-threads-serial`.

`CellGuard`'s drop is now `#[inline]`. Over all bench-det rows, the
element-store and arithmetic rows gain the most:

| row | change |
|---|---:|
| `bench-index-read+jit` | -1.2% |
| `int-arith` | -1.1% |
| `bench-hash+jit` | -0.7% |

No row regresses by 2% or more.
