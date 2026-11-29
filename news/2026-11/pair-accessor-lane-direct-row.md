# `$p.value` on a Pair variable skips the method-table walk

JSON::Fast's encoder calls `.value` (and `.key.Str`) on every pair it
writes. The topic is a variable, so the call is a `CallMethodMut`.

The Pair accessor lane (`vm_pair_accessor_lane.rs`) already proved there was
nothing in the way:
- the receiver is a plain Pair, not a QuantHash weight pair;
- the program declares, augments and wraps nothing;
- no `^find_method` intercepts the call.

It still resolved the row through `try_native_method`'s generic method-table
walk, about 2,000 instructions a call. It now calls the built-in `Pair` row
directly, which is the row that walk would find.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| 2,000 × `for %h.list { my $v = .value }` over 40 pairs | 1,071,422,420 Ir | 913,579,753 Ir (about -2,000 Ir per `.value`) |
