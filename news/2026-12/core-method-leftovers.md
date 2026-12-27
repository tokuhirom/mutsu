# Core methods refuse type objects and arguments the way rakudo does

`List.join`, `List.permutations`, `Str.sprintf`, `Seq.new(2)`, `Match.new(2)`,
`"a".IO.extension(2)` and similar calls now fail with rakudo's error instead of
an invented answer. `Date.new` and `DateTime.new` without arguments answer a
Failure, `Int.split("a")` splits an empty string with a warning, `\(1).new`
makes a Capture, `<42>.DateTime` counts seconds, and `Bag.raku` shows its array
keys without a `$`. (#25031)
