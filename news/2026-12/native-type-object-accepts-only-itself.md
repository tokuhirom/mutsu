# A native type object accepts only itself in `when`, `.ACCEPTS` and `.grep`

`when uint8`, `uint8.ACCEPTS(5)` and `.grep(int)` used the plain `Int` type
check, so any Int value, `Int` itself and every `Int` subclass type object
matched a native integer type. Only the infix `~~` op knew the native rule.
The shared smartmatch core now applies the same rule as `~~`: a native type
object (`int`, `uint8`, `num64`, `str`, a `native` declaration) accepts only
itself, as in rakudo.

Binary::Structured dispatches on `given $attr.type { when uint8 {...} ...
when StreamPosition {...} }` with `StreamPosition is Int`. Its last failing
test file, `t/050-stream-position.t`, now passes, so all 8 of its files pass
(#20929).
