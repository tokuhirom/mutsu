# `Grammar.parse` takes the one match of a `token` or `rule`

`grammar G { rule TOP { a*? } }; G.parse("a")` matched: when the start rule
stopped short of the end, `.parse` went back into it for a longer match. A
`token` or `rule` hands out one match, as in Rakudo, so the parse fails, and the
action of the start rule runs once. `regex TOP`, and a token that begins with
`:!ratchet`, still go on to the end.

In a `rule`, the blank in front of the separator of a list with an alias
(`$<n>=(a)+ % ","`) is no longer significant.
