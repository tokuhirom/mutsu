# `⇒` spells a pair

`⇒` (U+21D2) is read as `=>` wherever a pair can stand: `a ⇒ 5` quotes the word
on its left and is a named argument of a call, and `[⇒]`, `Z⇒`, `>>⇒>>` and
`&infix:<⇒>` build pairs. It was known only under `R`, and a parse error
elsewhere (#25209).

As in rakudo, `{a ⇒ 1}` is a hash and `{'a' ⇒ 1}` is a block: behind a key that
is no bare word only `=>` makes a hash.
