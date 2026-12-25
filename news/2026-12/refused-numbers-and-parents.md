# Text enum values, `exp`, dates and smileys are refused as in Rakudo

`+p` for an enum value that is no number, `"abc".exp(1)`, `DateTime.new(Date)`
and `Date.later(days => 1.5)` gave an answer; they fail now. `class D is Int:D`
says that `Int:D` does not support inheritance, and a signature shows
`$x = 3 + 4` as `$x = 7`.
