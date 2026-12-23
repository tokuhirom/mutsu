# A type name followed by arguments invokes the type

`Name(...)` with a type `Name` in scope is a coercion to that type, or its
`CALL-ME`, also when a `sub` of the same name is declared; the sub is reachable
as `&Name(...)`. mutsu did this for the core coercers (`Int(...)`) only and
called the sub for classes, enums, subsets, constants naming a type, and native
types (#23274).

A call of a core type without a coercer of its own (`Version("1.2")`,
`Cool(3)`, `Capture((1, 2))`) failed with "Unknown function". It now coerces, and a
type that cannot be coerced to (`num(3)`, `Pair(3)`) is refused with rakudo's
message.

A coercion takes no named arguments: `Foo(1, :a)` is now refused with rakudo's
message for classes, roles, subsets, native types and core types such as `Date`.
