# Operators over operands of two types answer as Rakudo

About 113,000 pairs of values were put through every built-in infix, reduction and
meta operator and compared with Rakudo. The answers that differed now agree:

- Arithmetic refuses a `Buf`, `Capture` or `Version` where a `Real` is asked for, reads
  a `Range` as its count beside anything but a `Real`, keeps a `Duration` in `%` and
  `mod`, and names both operands of a division by zero. `NaN` and `Inf` are no `Int`.
- `cmp` compares the strings of values that have no candidate in common (`True cmp "12"`,
  `5 cmp (3, 1)`), and `Zcmp`, `min` and `max` order as `cmp` does.
- `unicmp` and `coll` take only `Cool` values or two `Pair`s. A `Capture` is the list of
  its positionals to a set operator. `~&`, `~|` and `~^` work on the elements of two
  Blobs and refuse a `Buf` beside a string.
- `^^`, `?&`, `?|` and `?^` ask an operand's own `Bool`, and match a Regex against `$_`.
- A hyper operator keeps the lists in its result as items where Rakudo does.
- `[+]`, `Z*`, `R-` and the like refuse what the plain operator refuses.
