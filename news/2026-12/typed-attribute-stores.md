# Stores into typed attributes are about twice as fast

`$!x = $value` was fast only when the attribute was untyped or declared `Int`,
`Str`, `Num`, `Bool` or a native type. For any other type (`UInt`, `Numeric`,
`Real`, `Cool`, `Rat`, a class, an enum, `Int:D`) each store went through the
general assignment, and a compiled method stopped at it. mutsu now remembers
which kinds of values such an attribute takes, so the store costs about the
same as one into an `Int` attribute.

A setter of one attribute, microseconds a call: `UInt` 3.7 → 1.8, `Numeric`
3.7 → 1.6, `Cool` 3.1 → 1.4. After another method call in the same method,
where the compiled method used to stop every time: 3.9 → 1.6.

Attributes of a `subset` type still take the general assignment.
