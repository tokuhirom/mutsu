# List routines take their arguments by one rule

`unique`, `squish`, `repeated`, `max`, `min`, `minmax`, `classify`,
`categorize`, `reduce`, `produce`, `head`, `tail`, `skip`, `cache`, `slip`,
`reverse`, `sort` and the junction routines now bind their arguments in one
place, as their signatures say: a lone list is the values, a lone list in a `$`
variable is one value, several arguments are one value each. `head(2, $list)`
and `reduce(&f, $list)` used to take the list apart, `head($n, ...)` of an
endless list answered nothing, and `max($seq)` answered the `Seq` itself. 123 of
the 368 differences from rakudo in the argument matrix are gone (ADR-23782,
#23782).
