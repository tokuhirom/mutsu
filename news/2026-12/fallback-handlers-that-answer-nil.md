# `nqp::can` with a fallback handler that calculates `Nil`

`nqp::can($o, 'm')` is 0 when the handler of `.^add_fallback` calculates `Nil`
for `m`, and asking for a method that does not exist no longer searches for a
`FALLBACK` method each time.
