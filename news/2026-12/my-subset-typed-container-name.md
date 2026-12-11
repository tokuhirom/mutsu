# A typed container names a `my` element type by its source spelling

The `.raku` and `.^name` of a typed array or hash whose element type is a
lexically declared subset or class (`my subset U ...; my U @b`) printed the
type's storage name with its declaration-site id: `Array[U\01].new(7)`,
`Hash[U\01]`. The type-argument display name (`type_arg_display_name`) now
demangles it, and is the one implementation behind every type-check message's
expected type as well.

`Array[U].new(...)` and `Hash[U].new(...)` built their own type-check
messages, which also kept the storage name, said `in assignment to ;` and
quoted every hash value as a string; they now raise the shared
`X::TypeCheck::Assignment` (`Type check failed in assignment; expected U but
got Int (1)`), as rakudo does (#21034).
