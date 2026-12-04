# The supply serialize-group lock moves below `Value`

When a `Promise` that a supply block reacts to is resolved, the resolving
thread reserves a ticket in the block's serialize group. A pooled worker
redeems it later, so the reactions enter the block in the order their
promises were resolved (#7811). The promise wake path in `value/` took that
ticket from `runtime::native_methods`, which made three upward references
from `Value` into the runtime (#10779).

The serialize group itself is a self-contained `std::sync` primitive: a
re-entrant per-group lock, plus a ticket sequencer with one condvar per
parked holder. It moves, unchanged, to a new leaf module,
`supply_serialize`. The bookkeeping that decides which group a supply block
uses stays in the runtime. The lock and condvar protocol is the same code
as before. There is no new `unsafe`, and the threading behaviour does not
change.

The `check-layer-deps` baseline drops from 11 upward references to 8.
