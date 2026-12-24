# `and`, `or` and `xor` no longer bind tighter than `=` and `?? !!`

`($x = 0 or 5)` assigned 5 to `$x`, and so did `if ($x = 0 or 5) { ... }`; `(my $x = 0 or 5)` lost the
variable. The assignment is now the left operand of the word-logical, as in Rakudo: `$x` is 0 and the
parentheses give 5.

`1 xor 0 ?? 6 !! 0` was read as `(1 xor 0) ?? 6 !! 0`, and `1 ?? 2 !! 0 and 3` as
`1 ?? 2 !! (0 and 3)`. The word-logicals now take whole conditionals as their operands (#23526).
