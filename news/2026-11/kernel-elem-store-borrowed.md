# A loop-kernel element store no longer clones the array handle

A loop kernel's `@a[$i] = $v` went through `plain_array_node`, which cloned
the array's `Gc` handle and dropped it again on every store. That is one
atomic increment and decrement per element written.

The store now borrows the handle in place through `with_plain_array_gc`: the
slot's own word, or its `:=` binding cell with the cell's lock held for the
write. The checks are unchanged. The node accessors also move to
`src/vm/vm_kernel_elem_node.rs`.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| `benchmarks/bench-threads-serial.raku`, one warm workload (3 runs − 1 run, halved) | 25.49M Ir | 25.18M Ir (-1.2%) |
| `benchmarks/bench-index-store.raku` | 384,281,140 Ir | 378,513,043 Ir (-1.5%) |
