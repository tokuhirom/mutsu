# `a**!2..4` backtracks in a ratcheting regex

The greedy modifier of a `**` quantifier now does what `*!` and `+!` did
already: it lets a regex under `:ratchet` (and so a `token` or `rule`)
backtrack into the repetitions. `"xaaa" ~~ /:r x a**!2..4 a/` matches, where it
gave `Nil`.
