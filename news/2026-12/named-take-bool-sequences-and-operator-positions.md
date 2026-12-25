# `take a => 1`, sequences of Bools and `$(5; $a) = 2` follow Rakudo

`take a => 1` and `take :a` pass a named argument, which `take` drops, so they
take `Nil`; `take (a => 1)` still takes the pair. `False ... *` goes on with
`True` instead of counting, and `False` as an endpoint never ends a sequence.
`{ :a => 3 }` uses the pair `:a` as its key instead of replacing its value.
`$(5; $a) = 2` assigns to `$a`.

An error about operators that do not associate (`0 or 3 xor 4`) shows where the
expression starts, and the "Useless use" warning of `1 | 2 | 3`, `1 X 2` or
`1 max 2` points at the last operator, as Rakudo's does. The warning names
`$$a` and `%$a` as written. `$$.foo`, `$$*x` and `$$-1` are refused as uses of
Perl 5's `$$`.
