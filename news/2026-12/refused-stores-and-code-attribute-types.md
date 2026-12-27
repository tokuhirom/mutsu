# Refused stores leave typed variables alone, and `has Int &.x` works

- A refused element store no longer leaves an empty container behind. After
  `my Array[Int] $a; try $a[0] = "x"`, `$a` is still the type object. The same
  holds for `$obj.a[0] = "x"` and nested stores.
- A slice store keeps the elements stored before the refused one, and a slice
  of a typed array in a `$` variable is type-checked.
- The holes of a typed array are of its element type:
  `my Array[Int] $a; $a[2] = 5` gives `Array[Int].new(Int, Int, 5)`.
- `my Int() $x := "5"` binds the value unconverted and shares its container.
- `has Int &.x` holds a `Callable[Int]`. Before, no code of the right type
  could be stored in it, and `&!x = { ... }` in a method was not checked.
- `my &.c = { ... }` declares a class-level attribute.
