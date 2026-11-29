# `~` appends to a unique left string before asking about strands

`str_prim::concat` asked the strand join (ADR-0120) first, which measures
both operands and then declines a left `Str` whose flat buffer the join holds
alone — the common case in a chain like `$.name ~ " has " ~ $.legs ~ " legs"`,
where every join after the first appends to the buffer the previous one made.
A unique flat left with a `Str` or `Int` right is now appended in place
first, and `Value::str_appended_nfc` appends to a unique flat buffer where it
is instead of moving the `String` out of its body and back.

`$x = $n ~ " has " ~ $l ~ " legs"` in a loop: 3,676 → 3,561 instructions per
iteration; `benchmarks/bench-class.raku` 1,094.1M → 1,082.9M (profiling
build, callgrind, same main).
