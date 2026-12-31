# `where { 0 < $_ && $_ < 5 }` is answered without running a block

A method or multi candidate whose `where` clause was one comparison with an
integer literal was already checked without a frame. The same now holds for
comparisons joined by `&&` or `||`, chains (`0 < $_ < 5`), `%%`, `eq` and `ne`,
negations, literals joined by `|` and ranges, for an `Int` or a `Str` argument.
A program that declares an infix operator or wraps a routine keeps running the
clause.
