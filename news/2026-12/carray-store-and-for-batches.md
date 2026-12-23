# Cheaper `CArray[Str]` stores, `for ... -> $a, $b` loops and typed pushes

Writing an element of a `CArray` that holds references (`CArray[Str]`,
`CArray[Pointer]`) no longer looks the NQP op up by name for every store, and a
`for` loop with several parameters (`for @a.kv -> $i, $x`) binds each batch
straight out of the item list instead of building a small array per iteration.

Hot methods that call `$!row.push: $f`, push onto a typed array attribute
(`has Field @.fields`) or ask an object for its own `.Str` now run compiled to
the end instead of handing over to the interpreter at that line.

`$fh.get` and `$fh.lines` on a regular file read it in blocks instead of one
system call per byte.
