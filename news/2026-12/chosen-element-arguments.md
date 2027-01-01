# `f(k => %h<a> // 3)` hands on the element again

An element that `//`, `||`, `&&` or `?? !!` chose as a named argument arrived in
a slurpy `*%h` as a value, so a write to the entry died. The routine now gets
the element's container, as in Rakudo (#25904). The same holds for `item($x)`,
for a method call, and for the operand that a block answers
(`f(do { %h<a> // 3 })`).

`temp` and `let` of an entry that is a value, or of an entry of a `Map`, throw
`X::Localizer::NoContainer`.
