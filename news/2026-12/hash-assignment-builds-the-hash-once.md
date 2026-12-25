# A hash assignment builds the hash once

`%h = @l.map({ $_[0] => $_ })` built the same hash three times: once from the
Pairs, once more in the type check of the variable (also for an untyped one),
and once more to refill the variable's own container. A hash that nothing but
the assignment holds is now checked by type only where the variable has one,
and its entries are moved into the container (`hash_inplace_refill`,
`cell_store_giving_up`). The table is sized for the number of Pairs, and each
Pair's value is moved out of the Pair instead of being copied.

The callback itself got a body of its own for this use. When the reader of a
`.map` copies the value of every Pair, `{ $_[0] => $_ }` cannot show whether its
topic is the element or a copy, so the topic is a slot of the callback and the
Pair takes the plain value (`copied_pair_topic_block`).

Creating a closure whose body names only its upvalues builds its environment
from the values the upvalue array already holds (#23858). The slot of `self`, which every closure creation asked for with
two hash probes, is found once per compiled body (`CompiledCode::self_slot`).

Filling a hash from 85,000 topic elements: 101 -> 86 ms (profiling build, not
PGO, against the same `main`).

Refs #23857, #23858.
