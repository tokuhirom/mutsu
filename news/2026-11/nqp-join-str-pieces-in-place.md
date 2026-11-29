# `nqp::join` over a list of `Str`s no longer copies every piece

`nqp::join($sep, $list)` stringified every element of the list into a
`String` of its own, then joined the copies: one allocation and one free per
piece. JSON::Fast's `to-json` builds its output with `nqp::push_s` into a
`str` buffer and ends with `nqp::join("", @out)`, about 300 pieces per
document.

When every element is a `Str`, the pieces are now read in place. The new
`str_prim::join_str_values` and `str_prim::join` share one body (`join_by`),
so the result is NFC-normalized exactly as before. Any other list
stringifies its elements as it did.

callgrind and `valgrind` heap summary, profiling build, JIT on,
`BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| 2,000 × `nqp::join('', @out)` over 300 pieces | 509,959,907 Ir, 612,798 allocations | 142,267,734 Ir, 10,849 allocations |

That is about 113,000 instructions saved per join, so roughly 6.8M of a
`bench-json-fast-encode` warm workload's ~244M (60 encodes).
