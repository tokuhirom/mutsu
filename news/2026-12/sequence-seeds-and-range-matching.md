# Sequences keep their step, ranges and enums follow `.succ`

An endless `...` sequence whose step is not a whole `Int` was wrong from its
33rd term on: `(0.5, 1 ... *)[39]` was 17 instead of 20, and `("a" ... *)`
turned into numbers. Strings now step by `.succ`/`.pred` (`"z"` is followed by
`"aa"`), the first seed that is the endpoint ends the sequence (`1, 1 ... 1` is
`(1)`), and terms go on past 64 bits.

`("a".."c") ~~ (-Inf..Inf)` and ranges with NaN no longer match, an empty range
`~~ 0`, and `%h ~~ {a => Mu}` compares with `eqv` as `Map.ACCEPTS` does.
`Range.Capture` has `:infinite`, and elements of an open range past 64 bits are
big integers. An enum variant without a value takes the `.succ` of the one
before it, whatever its type (#23507).
