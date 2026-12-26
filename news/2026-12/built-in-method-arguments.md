# Built-in methods refuse arguments that no candidate takes

`5.max(2)`, `5.reduce(2)`, `"a".index(*)`, `5.uniprop(2)`, `(1, 2).classify(2)`,
`$date.earlier(2)` and `Date.new((1, 2))` are errors as in Rakudo; mutsu answered
something made up. A list given for a number or a string is coerced instead of losing the
method: `5.round((1, 2))` is `6`, `"abc".chop((1, 2))` is `a`, and
`(1, 2).join((3, 4))` is `13 42`. Every `Cool` value has `chomp($needle)` and `samespace`.
