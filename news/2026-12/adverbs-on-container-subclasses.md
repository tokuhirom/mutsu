# Subscripts of classes that inherit from Hash and Array

An instance of a class that `is Hash`, `is Map` or `is Array` now answers the
subscript adverbs `:p`, `:k`, `:v` and `:kv`, alone and with `:delete` and
`:exists`; it used to answer an empty list. A key stored in an
`is Hash[Int, Int]` instance is found again, and `$h<a b> = 1` on a typed one
gives the second key the default value.

`AT-POS`, `ASSIGN-POS`, `BIND-POS` and `DELETE-POS` take `True`, an enum value
and an `Int` with a role as the index, and `@endless[True]` no longer fails.
