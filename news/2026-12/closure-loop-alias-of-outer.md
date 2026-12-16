# A closure keeps a loop-body alias of an outer variable

A closure made in a `while`/`for` body or an `if` branch that captures
`my $y := $outer` or `my \w = $k` now sees later writes to the outer
variable, as in Rakudo. Before, the per-iteration snapshot of loop-local
captures froze the alias to the value it had when the closure was made
(#22400).
