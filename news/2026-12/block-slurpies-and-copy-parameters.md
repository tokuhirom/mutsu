# What a block's `@_` holds, and the type of a loop's `is copy` parameter

- `if 5 { @_[0] = 7 }`, and the same in `unless`, `with`, `given`, `while` and
  `for 1, 2 { ... }`, is refused: the block was given a plain value, so the
  element has no container. `-> *@a` behaves the same.
- `{ %_ } given 5` and `{ %_ } for 1` die with "Too many positionals passed":
  such a block takes named arguments only.
- `for @a -> Int $x is copy { $x = "a" }` is a type error, as it is in a
  routine, and `-> Int() $x is copy` coerces what is assigned to it. With
  several parameters as well.
- A typed variable outside a loop no longer constrains an `is copy` parameter of
  the same name.
- `$x := "a"` is checked against the type of an `Int $x is copy` or
  `Int $x is rw` parameter, in routines, blocks and loops.
