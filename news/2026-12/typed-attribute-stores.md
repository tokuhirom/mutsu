# Stores into typed attributes are about twice as fast

`$!x = $value` was fast only when the attribute was untyped or declared `Int`,
`Str`, `Num`, `Bool` or a native type. For any other type (`UInt`, `Numeric`,
`Real`, `Cool`, `Rat`, a class, an enum, `Int:D`) each store went through the
general assignment, and a compiled method stopped at it. mutsu now remembers
which kinds of values such an attribute takes, so the store costs about the
same as one into an `Int` attribute.

A setter of one attribute, microseconds a call: `UInt` 2.3 → 0.35, `Numeric`
2.3 → 0.31, `Int:D` 2.1 → 0.34. After another method call in the same method,
where the compiled method used to stop every time: 3.2 → 0.50.

Attributes of a `subset` type still take the general assignment.

A compiled method also takes an enum value as an argument now; it used to stop
there every time. A setter called with one: 2.5 → 1.1.
