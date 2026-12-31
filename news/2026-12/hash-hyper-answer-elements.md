# The hash a hyper answers has containers for its elements

`(!«%h).raku`, `(%h »==» 1).raku` and `%h».defined.raku` print
`{:a(Bool::False)}` as Rakudo does, not `{:!a}`. `%h.push($bag)` and `.append` take a
Set, a Bag or a Mix as one item, which warns "Trailing item in Hash.push".
