# Refusals of signatures, `does` and type subscripts match Rakudo's

- `sub f(**$v) { }` parses and is refused, as `+$v` is, with "Parameter **
  quantifier not applicable to sigil '$'"; the order of the parameters is
  judged first.
- `$x does (A, B)` and `$x does 5` on an Int or a Str die with "did you mean
  'but'?". A single role is still mixed in.
- `L[Int]` of a class that inherits from `List`, `Map` or a plain class is
  refused when the unit is compiled.
- `5[*-2]` is a Failure instead of Nil (#23190).
