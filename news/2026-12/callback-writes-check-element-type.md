# Writes in a `.map` or `.grep` block follow the element's type

`$_` in a `.map` or `.grep` block is the element itself, but what the block
assigned to it was stored unchecked: `my Int @a = 1, 2; @a.map({ $_ = "x" })`
left a string in an `Int` array. Such a write is now checked against the
element's type, converted by a coercion type, and wrapped to the width of a
native type, for plain, shaped and native arrays. `s///` and `tr///` on such an
element are checked too, in a `for` loop as well.

Smaller fixes that came with it (#23510):

- `my @a[1] = %h` fills the array with the hash's pairs.
- Unset elements of a typed shaped `state` array are the element type.
- `DELETE-POS` and `DELETE-KEY` exist on every object: they answer `Nil` for a
  type object and fail with "Can not remove elements from a Int" for a value. A
  `List` refuses as well; it used to answer the element.
- `$x.AT-POS(1)` on an undefined variable is `(Any)`.
- `utf32.new(65).decode` fails with "Unknown string encoding: 'utf-32'".
