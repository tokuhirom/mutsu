# Assigning through `substr-rw` obeys the container it writes to

- `"abcdef".substr-rw(1, 2) = "X"` dies with `'substr-rw' requires a writeable
  container`; it did nothing. So do the result of a method, an expression, a
  readonly accessor, an `@` variable, and an element of a `List` or `Map`.
  Without an assignment, the call answers a `Failure`.
- A typed variable checks the value: `my Int $i = 12345; $i.substr-rw(1, 1) = "9"`
  dies and keeps `12345`. It stored the `Str`.
- A value that is no string is replaced by its text when `substr-rw` is called.
- `Any` has no `substr-rw`, and an undefined `Str` or `Int` matches no candidate
  (#24681).
