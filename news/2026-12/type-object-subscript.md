# `$x[0]` of an unassigned variable reads an element

`my Int $x; $x[0]` answered the made-up type `Int[0]`. As in Rakudo, only a
subscript on a type name parameterizes it; on any other expression that holds
a type object it reads an element, so `$x[0]` is `Any` and `$x[0, 1]` is
`(Any, Any)` (#23159). A type name that takes no type argument (`Int[0]`,
`Seq[Int]`) is refused with X::NotParametric.
