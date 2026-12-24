# A Blob is identified by its content

`Blob.new(1) === Blob.new(1)` is `True`, and `.WHICH`, `unique`, `set` and
object hash keys agree: a `Blob` is an immutable value. A `Buf` is still an
object of its own.

`[$slip]` holds the `Slip` as one element when a scalar variable holds it.
Assigning through `substr-rw` to an allomorph such as `<-42>` stores the new
string; the write was lost.
