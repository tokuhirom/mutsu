# A block's `my class Int` leaves the other `Int`s alone

- `my Int @a` and `sub f(Int @x)` outside of a block that declares
  `my class Int` mean the built-in type, and the array binds to the parameter.
  The call failed with "expected Positional[Int] but got Array[Int]". The same
  held for hashes, `~~ Positional[Int]`, `.of` and `.keyof`.
- A built-in type object (`1.WHAT`) is no longer taken for the block's own class
  of that name, and `Array[Int]` is no array of it.
- Assigning to a whole array or hash inside a routine always checks the elements
  and fills the variable's own container. In small routines
  `my Str @y; @y = 1, 2` was accepted, `@y = $array` put the caller's array in
  the place of `@y`, and a `$r := @y` made before did not see the assignment.
