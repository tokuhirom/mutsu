# Buffers with elements wider than a byte keep all their bits

- `buf16`, `buf32`, `buf64` and signed buffers lost the high bytes of their
  elements in `~`, `~^`, `eq`, `cmp`, `~~`, `.decode` and `.batch`.
- `cmp` of buffers puts the shorter one first, as in rakudo, and two different
  buffer types are refused.
- `.subbuf` with a window outside the buffer is a Failure, and a store through
  `.subbuf-rw` to such a window throws. It used to append.
- `"ab".encode x 2` and `"ab".encode ~~ "ab"` read the bytes as text.
- `Proc::Async.write` refuses a buffer with wide elements.
- A `Seq` that is an element of a list is read once, like any other `Seq`: the
  second read throws `X::Seq::Consumed`.
- `@a[-Inf..2]` and `@a[*..2]` throw `X::Numeric::CannotConvert`.
- `Set + 1`, `Bag == 1`, `utf8 + 1` and `Buf.Int` on the type objects throw, and
  `-("1".."3")` is -3.
