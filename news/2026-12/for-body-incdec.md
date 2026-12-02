# `$count++` in a `for` body is a plain integer step

`$acc++ if $line ~~ /…/` inside `for @lines -> $line { … }` cost about 944 instructions per
increment. Two things made it slow.

- Every `++`/`--` inside a `for` body was counted as a by-name access of its variable, so the
  variable was mirrored into the name-keyed environment on every step. The op carries the
  variable's slot, and a slow path that falls back to a by-name lookup looks the slot up
  first, as it does outside a loop. Such an op no longer counts as a by-name access.
- The narrow integer step of ADR-18357 applied to `my int` locals only. An untyped `my $n`
  the chunk declares itself is settled by the same compile-time facts: nothing reads it by
  name, it is never readonly, a parameter, a free variable or `state`, and it has no
  constraint to check. It now takes the same step. The step still checks at run time that the
  slot holds an `Int` and that the result stays inside the `i64` range. Anything else (a
  `Str` to step, a value about to promote to a big integer, an undefined variable) takes
  the generic op as before.

One increment now costs about 273 instructions. Callgrind Ir, `BENCH_DET=1`, warm:
`bench-regex-assertion` −4.47%. Seventeen rows measured; no other row moved by more than
0.62%.
