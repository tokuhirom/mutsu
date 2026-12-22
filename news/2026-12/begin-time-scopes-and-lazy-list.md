# BEGIN-time scopes, twin routines and a lazy `.List`

Two routines written with the same text on one line, each in its own block, now see their own block's lexicals instead of sharing the first one's. A user `trait_mod:<is>` handler declared in a block can call that block's subs and runs once per traited routine. A `BEGIN` in a `subset`'s `where` runs in an `EVAL` too, a `BEGIN` that reaches a sub declared further down in its block fails to compile as it does in rakudo, and so does `use lib f()` with a later `f`. `.List` on a `.map` or `.grep` pulls the elements as they are read, `{ $^c }` no longer draws a "Useless use" worry, and about 60 `X::Syntax::*` exceptions answer rakudo's message.

A routine nested in one `EVAL`'d unit is no longer run in place of one with the same text in another `EVAL`: `EVAL 'sub o { sub h { 2 }; sub g { h() }; g() }; o()'` answered the `h` of an earlier `EVAL`.
