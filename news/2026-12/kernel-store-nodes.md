# Loop-kernel array stores write through the node resolved at entry

A loop kernel that stores into an array (`@slots[$i] = $v`) found the array
again on every store: the slot's word, its view, the `:=` binding cell's lock,
the node's view and the cell guard's drop. That was about half of a store's
cost, and none of it can change while the kernel runs. Re-seating the slot,
the cell or the array's metadata takes code, a kernel runs none, and the entry
already refuses to run a kernel once a second mutator thread exists.

The entry now resolves each stored array's node once, holds its handle for
the run, and the store helpers write through it. Reads of an array the region
does not store into already work this way, through the run's element views.

`bench-threads-serial+jit` does 14.9% fewer instructions, and
`bench-index-store+jit` 3.4% fewer (`BENCH_DET`). This is the second slice of
#19848, the run-time part of `bench-threads-serial+jit`'s 1.15x against
rakupp.
