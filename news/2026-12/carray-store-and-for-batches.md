# Cheaper `CArray[Str]` stores and `for ... -> $a, $b` loops

Writing an element of a `CArray` that holds references (`CArray[Str]`,
`CArray[Pointer]`) no longer looks the NQP op up by name for every store, and a
`for` loop with several parameters (`for @a.kv -> $i, $x`) binds each batch
straight out of the item list instead of building a small array per iteration.
