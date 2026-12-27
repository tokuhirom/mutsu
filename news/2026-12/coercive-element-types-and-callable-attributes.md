# Coercive element types, attribute types and code called with what it takes

- The default of an `Array` or `Hash` of a coercion type, and what a deleted
  element reads as, is the type object of the target: `my Int() @a` answers
  `Int` where it answered `Int(Any)`.
- `Array[Int].new ~~ Positional[Int()]` is `True`: a coercion type as the
  argument of a role takes what is of its target or of its source. A parameter
  `Int() @c` is narrower than a plain `@c`.
- A return type `UInt()` refuses a value that converts to a negative `Int`,
  with `X::Coerce::Impossible`.
- `.type` of an attribute is the type of its container: `Array[Int]` for
  `has Int @.x is Array`, `Associative[Int,Str]` for `has Int %.x{Str}`. A
  routine stored in `has Int &.x` must return `Int`.
- A class can declare a code attribute of its own, `my &.x` or `our Int &.x`.
- `* [~~] 2` is a `WhateverCode`, as `* ~~ 2` is.
- A routine without a parameter can stand to the right of `andthen`, and
  `{ ; }.cando(\(1))` finds the block.
- `.min(:by)`, `.max(:by)` and `.minmax` call the key routine once per value.
- `constant @c = gather { … }` holds the values that are taken; it was empty.
- An object of a class that does `Associative[Any, Int]` binds to a `%`
  variable.
