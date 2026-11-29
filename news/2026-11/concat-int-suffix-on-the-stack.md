# `~` writes an Int suffix on the stack and copies a shared left with headroom

Two allocations came off the common string join `$.name ~ " has " ~ $.legs ~
" legs"`:

- an `Int` right operand was formatted into a heap `String`, copied into the
  result and freed; it is now written from a stack buffer
  (`str_prim::decimal::IntDecimal`, the routine interpolation already uses);
- the first join of a chain copies its shared left operand (a literal or an
  attribute value is always shared), and that copy was sized exactly, so each
  join after it reallocated. The copy now gets a power-of-two buffer of at
  least 32 bytes (glibc's smallest chunk holds 24 anyway), and the in-place
  joins that follow fit in it.

`$x = $n ~ " has " ~ $l ~ " legs"` in a loop: 4,164 → 3,736 instructions per
iteration; `benchmarks/bench-class.raku` 1,238.4M → 1,220.6M (profiling build,
callgrind, same main).
