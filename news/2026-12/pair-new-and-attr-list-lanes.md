# `Pair.new(k, v)` and `@.attr` take short VM lanes

`Pair.new(key, value)` on the built-in `Pair` reached its native constructor only after
the plain-method lane, the native method probe, the Seq/lazy/storage receiver gates and
the compiled-method dispatch had each declined the type object (about 25k instructions
per call). A new lane builds the `Pair` directly when both arguments are plain values (a
built-in scalar or a non-lazy Array/List); a variable, a named argument, a `Seq` or a
user-declared `Pair` class still takes the general path.

`@.attr` compiles to `self.attr.list`, and `.list` on an Array walked the general
`CallMethod` path (about 13k instructions) before answering the Array itself. It now
joins the `.elems` / `.end` / `.head` / `.tail` array lane, which calls the same `List.list`
method-table row.

Both show up in `Math::SparseMatrix::CSR` (Anton's `Classification.raku` benchmark), whose
`rules` method builds one `Pair` per stored value and reads `@.values` / `@.col-index`
inside its loops.
