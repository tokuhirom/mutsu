# A multi-dimensional store checks the element types below the first level

`my Hash[Int] %n; %n{"a";"b"} = 1.5` and `my Array[Int] @n; @n[0;0, 1] = 1, "x"`
stored values of the wrong type. They are refused now, and a refused store
leaves no empty level behind. A negative index in a slice is out of range, and
`@a[0;*-1] = 5` stores in a missing `@a[0]`.

`@a[1]:delete; @a.grep({ $_++; True })` keeps what the block stored in the
deleted element.
