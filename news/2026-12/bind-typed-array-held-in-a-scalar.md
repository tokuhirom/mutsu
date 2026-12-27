# `my @z := $x` binds a typed array that `$x` holds

With `$x` holding an `Array[Int].new(...)`, a `Hash[Int]` or an object of a
`class M is Array`, writes through the bound name reach `$x`; they went to a
copy. `temp @a[0;1] = 9` and `let` take several dimensions, and a new element
of a typed array or hash goes back to its type instead of `(Any)`.
