# `my \y = $i` in a loop stays in the loop kernel

A sigilless declaration bound to a variable (`my \y = $i`) inside a loop now runs in the native
loop kernel, like `my $y := $i` does: the declaration runs once per kernel run, and a read of `y`
reads `$i`'s lane, so `y` follows every later change of `$i`. On a profiling build (callgrind slope
per iteration), `my \y = $i; $x = y; $i = $i + 1` went from 15.3k to about 10 instructions
(#22399).
