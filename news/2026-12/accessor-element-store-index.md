# Element stores through an accessor take every `[ ]` index

`$p.a["1"] = 5`, `$p.a[1.5] = 5`, `$p.a[True] = 5`, `$p.a[*-1] = 5`,
`$p.a[*] = 7, 8` and `$p.a[$i, 2] = 7, 8` on an Array attribute died with "Type
Array does not support associative indexing". The index is now converted as in
a store into a named array: a string or a non-integer number names the element
its `Int` does, and `*-1` counts from the end. `++` and `+=` follow.

The value of `my ()` is the empty list instead of `Nil`.
