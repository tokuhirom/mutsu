# The loop kernel's shared element store skips the stack

A loop kernel storing an `Int` into a thread-shared captured array (#19565)
called `try_shared_in_range_store`. That function reads its index and value
from the interpreter stack and pushes the expression's itemized result back,
so the kernel helper pushed two values, popped the result and boxed both
operands on every store. The store's conditions and the store itself now
live in `shared_in_range_store_word`, which takes the index and value
directly. The kernel calls it, and `try_shared_in_range_store` keeps its
stack contract as a thin wrapper.

A store drops from 884 to 697 instructions. A single writer thread's 28,000
stores go from ~6.4 ms to ~4.2 ms, and `bench-threads` from 129.4M to 124.2M
instructions. Four writers on one array stay bound by the store's stripe
locks; that cost is #19582.
