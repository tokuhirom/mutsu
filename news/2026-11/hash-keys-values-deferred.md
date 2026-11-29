# `%h.keys.elems` and `%h.values.elems` copy nothing

`%h.keys` built a `Seq` of every key up front: a fresh `String` and a `Str`
box for each entry. `%h.values` copied every value the same way. `.elems` then
counted the copy, about 700 instructions and 1.5 allocations an entry per call.

Both methods now return a deferred `Seq`, as Rakudo's mappy iterator does. A
new pure source, `ListGen::Mappy`, holds the hash, and its first read takes
the snapshot. `.elems` on a `Seq` nobody has read yet now asks its source for
the count when the source knows it without pulling: a hash's `.keys` or
`.values`, or an Array's `.keys`. Both method-call opcodes, and
`dispatch_elems_method`, ask before they reify the receiver, so `$k.elems` on
a variable holding the Seq is O(1) too.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| 10 × `%h.keys.elems` + 10 × `%h.values.elems`, 10,000 entries | 179,946,727 Ir, 224,424 allocations | 67,420,996 Ir, 24,385 allocations |
| 200 × `my $k = %h.keys; %h<x> = $_; $c += $k.elems` | 2,267,368,811 Ir | 22,325,683 Ir |
| `benchmarks/bench-hash.raku` | 105,618,274 Ir, 83,055 allocations | 94,350,797 Ir, 63,055 allocations |

The second row also changes its answer to `raku`'s. Its stores write the node
in place, so `$k.elems` now counts the key stored after the `.keys` call, as
Rakudo's live iterator does (2000200, which was 2000199 before).
