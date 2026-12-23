# `[*]` over Ints multiplies as a balanced product

`[*] 1 .. $n` multiplied an ever longer BigInt by one element at a time and wrote a new number at
each step, so its cost grew with the square of the result's length. `[*]` and `.reduce(&[*])` over
plain Ints now share one routine (`src/builtins/arith/product.rs`): small factors are gathered into
machine words, and the partial products are multiplied pairwise, where both sides have about the
same length (#23242).

Anything that is not a plain Int, a user `infix:<*>`, and `[\*]` keep the left fold.
