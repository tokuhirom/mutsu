# A `buf8` parameter binds the buffer itself

A `$` parameter typed with a sized buffer alias (`buf8`, `blob16`, `buf64`,
...) was bound inside a read-only Scalar. The binder looks the nominal type up
in the builtin type catalog, which keys sized buffers by their parameterized
name (`Buf[uint8]`), so the alias missed and was treated as a type that needs
the wrap. Rakudo wraps only an `Iterable`-related type, and a buffer is not one.

Returning such a parameter therefore handed back the Scalar, and
`$fh.write: f()` printed the buffer's gist (`Buf[uint8]:0x<03>`) instead of
writing its byte. This turned Native::Packing's `t/read.t` red (#20199).

The alias is now normalized to its parameterized name before the catalog
lookup, through the same `normalize_buf_type_name` the buffer constructors use.
`utf8` keeps its own catalog row. Native::Packing 0.0.6 passes all six of its
test files again, as on rakudo.
