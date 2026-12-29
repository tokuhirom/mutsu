# Ranges of Dates without an end, paths and Durations

A range steps by `.succ` while the value is not after its end by `cmp`, for any
kind of ends. `Date.new("2020-01-01") .. *`, `$date .. "2020-01-03"`,
`"a".IO .. "c".IO` and a range of two Durations list their elements; before,
such a range was its own only element.

A range whose start has no `.succ` (`Any..5`, `v1..v3`, two `DateTime`s) throws
`X::Range::CannotIterate` when something iterates it, and `(Any..Any).tree` no
longer overflows the stack. `Str..Str` is one `Str`, `(1..Any)` is empty, and
`(1..*).reverse` answers a Failure instead of throwing.
