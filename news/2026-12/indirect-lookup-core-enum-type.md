# `::('Order')` is the Order type object

`::('Order')` answered the string `"Order"`, so `::('Order') === Order` was false (#21197). The
same held for `Endian`, `Signal`, `SeekType`, `PromiseStatus` and `FileChangeEvent`: the base
env tier that serves the core enums (`builtin_enum_consts.rs`) built each one's type name as a
`Str`, and only `ProtocolFamily` as its type object. The bare word `Order` was right only because
it takes a different path.

Every core enum's type name is now its type object in that tier too, so an indirect lookup by name
gives the same object the bare word does, as on rakudo.
