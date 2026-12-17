# A `given`/`when` ladder over an `Int` runs in the native loop kernel

ADR-22515 D3. A loop kernel now admits the flattened ladder's three ops. The topic store is a slot
write, each `when` with an `Int` literal is a machine compare against the `Int` topic, and the
leave keeps the value of the clause that ran. A counted loop around such a ladder runs natively
instead of op by op. A `Num` literal, a non-`Int` topic or a ladder that leaves no value still
declines, as does any op the kernel does not know.

Raku++'s `mainwhen` kernel went from about 42 ms to about 12 ms (80 ms before ADR-22515). It is
now level with rakupp 5.12, which takes about 15 ms. The `if`/`elsif` form of the same loop takes
10 ms.
