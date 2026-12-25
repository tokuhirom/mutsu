# `%h[*-1]`, `$obj[*-1]` and `set(...)[*-1]` read the value itself

A `[...]` whose index is code gets the element count of the value, and a value
that is not `Positional` is then read as a list of one item. `%h[*-1]` of a
one-key hash answered an empty value, a plain object answered `Nil` and a Set
answered `False`; all of them now answer the value itself, or the same
"Effective index out of range" Failure as Rakudo (#23190).

A class that `is Array[Int]` or `is Hash[Int]` takes type arguments
(`IntList[Str].new`), and a missing element of its type object is `Int`.
`self.from` in the code of a subrule is where the calling rule began.
