# `.^enum_from_value` matches by the value's string form

`EnumHOW.enum_from_value` compared values with `eqv`, so
`Order.^enum_from_value("0")`, or the `IntStr` `0` a `<--order 0>` word list
yields, answered `Mu`. Rakudo keys its value table by the value's Str, so all
of these answer `Same`, as does `0e0`, while `"00"` still answers `Mu`.
Getopt::Long converts enum-typed options this way. Its `t/basic.rakutest`
died on `--order 0`, which made the dist red in the REA-only sweep.
