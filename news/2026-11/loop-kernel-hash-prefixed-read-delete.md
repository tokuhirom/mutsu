# `%h{"key-$i"}` reads and `:delete`s run inside a loop kernel

Loop kernels already stored into a hash under a `"prefix$i"` key (#19457), but
two loops in the same shape still ran on the JIT outside a kernel:

- reading `$c += %h{"key-$i"}`, about 3,500 instructions an iteration;
- deleting `%h{"key-$i"}:delete`, about 3,300.

Each built the key `Str`, ran the generic element read or the lean delete,
and paid the loop's own per-iteration cost.

Both shapes now lower in the kernel.

- **Reads.** A hash read whose key is the interpolation of a `Str` constant and
  an `Int`, or a plain `Int`, calls `kernel_hash_read_prefixed_{int,num}`. The
  helper writes the key text on the stack (a heap `String` only past 64
  bytes), looks it up, and declines for an absent, bound or non-numeric entry.
- **Deletes.** A sink-context `%h{...}:delete` on a plain declared hash is a
  kernel store, under the lean delete's conditions (#19420). An absent key is
  no change; a bind token or Proxy entry declines.

The region still may not read and delete the same hash, so that loop runs
generically as before.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| `benchmarks/bench-hash.raku` | 105,721,903 Ir, 83,065 allocations | 64,918,275 Ir, 53,381 allocations (-39%) |
| 10,000 × `$c += %h{"key-$i"}` | 52,823,671 Ir | 24,923,483 Ir |
| 5,000 × `%h{"key-$i"}:delete` | 34,166,034 Ir | 23,183,273 Ir |
