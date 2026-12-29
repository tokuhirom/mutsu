# Calls that pass a typed array

A sub or method with an `Int @x`, `num @x`, `Str %x` or another parameter of a
built-in element type took the slow call path on every call. When the argument
declares the same element type, it now binds as to an untyped `@x`.

`int @x` also accepted an `Int` array, so `multi f(int @x)` won over
`multi f(Int @x)`. A native element type now takes only an array of that type,
as in Rakudo.
