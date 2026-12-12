# `Num.base`, `Num ** Int` and a multi family as a `.subst` replacement

Num::HexFloat converts between `Num`s and C99 hex-float strings, and its
suite tripped over three separate gaps.

`Num.base($radix, $digits)` turned the double into a decimal approximation
first, so the trailing hex digits were noise: `log(2).base(16, 14)` gave
`0.B17217F7D1CF72` instead of `0.B17217F7D1CF78`, and an integer part past 64
bits saturated (`1e20.base(16)`). It now reads the fraction digit by digit in
floating point the way rakudo's `Real.base` does, so a power-of-two radix
renders the exact binary value, `.base($radix)` without a digit count stops
after `1e8.log($radix)` digits (`pi.base(10)` is `3.14159265`), and the last
digit rounds half up into the integer part. The method row and the
`:strip`-adverb form share the one implementation.

`Num ** Int` used Rust's `powi`, whose repeated squaring overflowed
`2e0 ** -1074` to `1 / Inf` and rounded differently from C's `pow`. It now
uses `pow`, as rakudo's `nqp::pow_n` does: `2e0 ** -1074` is `5e-324`, and
`1.1e0 ** 10` is `2.5937424601000023` like rakudo's. An `Int` base with a large
negative integral `Num` exponent gets the same treatment.

A `proto`/`multi` family passed to `.subst` as `&from-hexfloat` was called with
no argument, so no candidate matched and every replacement was empty. It now
receives the Match like a plain sub does.
