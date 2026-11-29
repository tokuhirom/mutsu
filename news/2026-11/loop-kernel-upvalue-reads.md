# Loop kernels read captured variables

A counted loop that only does machine arithmetic runs as a loop kernel
(ADR-19288 D5). Such a loop inside a closure or a `start` block used to
decline the kernel as soon as it read a captured variable:
`$s += @alias[$i +& 255] + $sref` paid the interpreter's per-iteration cost.

`GetUpvalue` and `IndexUpvalue` of an `Int` are now kernel operations. Each
iteration reads the captured cell, or the cell's published cross-thread
snapshot, through a helper that asks the same functions the interpreter ops
ask. A write another thread makes is seen by the next read, and every other
shape (a non-`Int` value, a hole, a user `postcircumfix:<[ ]>`, a lazy thunk)
reruns its iteration on the generic path.

Per iteration, a captured array element read drops from 2,213 to 711
instructions and a captured scalar read from 1,477 to 249. `bench-threads`
drops from 503.7M to 202.2M instructions (−60%, callgrind), and its timed
section from ~0.027 s to ~0.017 s.
