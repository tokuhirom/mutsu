# A rational with many digits works with a `Num`

`0.1234567890123456789 / 1e0` answered 0, and so did every division between a
`Num` and a `Rat` or `FatRat` whose numerator or denominator needs more than 64
bits. They divide now. The other operators and comparisons use the `Num`
nearest to the rational, the one `.Num` gives, where the last digit could
differ before.
