# A native array refuses a type object as it refuses Nil

`my int @d = 1, 2; @d.push(Int)` stored the `Int` type object in an `int`
array, and `@d = 1, Any` stored `0` for the `Any`. A native element holds a
native value, and a type object boxes none, so rakudo refuses both. The
refusal #21189 made for a `Nil` now covers a type object too, through every
store (element assignment, `push`/`unshift`/`append`, list assignment and
`STORE`), with rakudo's wording for each operation naming the type object
("Type check failed in push to int array; expected int but got Int (Int)",
"Cannot unbox a type object (Any) to an int.") (#21395).
