# Expressions of `int` variables wrap as a whole

`$s + $i * $i` of three `my int` variables is native arithmetic throughout: it
wraps at 64 bits. Before, only an operator with a variable or literal on both
sides did, and storing the sum in an `int` died with "Cannot unbox".

`**` of `int` operands wraps too, and a negative exponent answers `0`, as in
Rakudo. `$i²` still makes an `Int`.

A sub that updates a native variable outside it (`$v /= 2`, `$v ~= 1`) dies when
the result does not unbox to the variable's type. The value was stored.

Constants follow Rakudo's rules. `$max + 4294967296` and `$max + 5 * 7` wrap,
and so does an operator written several times (`$a + 4 + $b`). An operation with
a negative number wraps itself, but its answer is an `Int` in parentheses or
beside a literal: `$max - ($i * -1)` is 9223372036854775810.
