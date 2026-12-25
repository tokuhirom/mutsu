# A positional Junction argument threads before a named one

`f(any(1, 2), :b(all(3, 4)))` threaded over the named `all` first and gave
`all(any(...), any(...))`. Positional Junctions now come first whatever their
kind, as in Rakudo, which can change the truth value of the result.
