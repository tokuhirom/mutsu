# Methods and operators that change a container agree with Rakudo

- An element of a `BagHash` stores the `.Int` of what is assigned and one of a
  `MixHash` its `.Real`: `$bag<a> = <x y>` is 2, where it stored 1. The
  assignment answers the stored number.
- `STORE` of a `SetHash`, `BagHash` or `MixHash` reads the items of any list
  (`$b.STORE(1..2)`), takes keys and weights as two lists, and refuses a type
  object.
- `$v += *;` as a statement no longer overwrites `$v` with a `WhateverCode`.
- `$list.ASSIGN-POS(0, 7)` no longer changes an immutable `List`, and
  `5.STORE(1)`, `5.ASSIGN-KEY("a", 1)` and `%h.DELETE-KEY(1, 2)` throw what
  Rakudo throws instead of "No such method".
- `[1, 2, 3].grab` works on an array that is in no `@` variable.
- Errors name the element type of a container (`Array[Str]`, `Hash[Int]`).
- `(1..3) + (1..2)` is 5 (both Ranges are counts), and a Range without an end
  counts as `Inf`. `%h cmp <a z>` compares the pairs of the Hash. `STORE` on a
  shaped array keeps its shape.
