# `&?BLOCK` works in a block that runs in place

`&?BLOCK` was `Nil` in a bare block, in the body of `given`, `do` or `try` and
in a phaser, and calling it died with "Unknown function: ?BLOCK". It is now the
block, so `{ say $n; &?BLOCK() if $n++ < 3 }` calls itself. In a sub or a
method, and in an `if`, `with`, `while` or `loop` written directly in one, it is
the routine, as in rakudo.
