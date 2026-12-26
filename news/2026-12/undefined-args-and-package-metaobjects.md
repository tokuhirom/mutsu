# Undefined subscripts and paths, exceptions of a CONTROL block, and package metaobjects follow rakudo

`%h{Nil}` read the whole hash; it is the entry of the empty string now, with a
warning. A type object as a `[ ]` subscript is refused in stores, increments and
adverbs as in reads, by a message that names the array, and numifies in a slice.
`open(Any)`, `copy($file, Any)` and the like refuse what cannot be a path.

An exception that a `CONTROL` block raises, also by `.throw` of a warning, leaves
the block the `CONTROL` is in: the `CATCH` beside it no longer takes it.
`try { no fatal; ... }`
answers a `Failure` as it is.

A `module`, a `package` and a `subset` refuse the metamethods that only classes
have (`.^methods`, `.^mro`), and a `package` cannot be instantiated. Several
messages of capture parameters and NativeCall match rakudo's.
