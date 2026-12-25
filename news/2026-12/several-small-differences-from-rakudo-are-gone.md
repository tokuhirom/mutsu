# Several small differences from Rakudo are gone

- `%h{2..5}:delete` deletes the key of each item of the range, and a type
  object is deleted from an object hash that a scalar holds.
- `Array[K]` inside a module finds a class `K` of that module.
- A `Slip` that is written as an item of a capture, `\(1, slip(2, 3))`, stays
  one item.
- `tr///` on an object whose class is not `Cool` dies.
- `push @a, |%h` and `push @a, |$pair` die as `push @a, :a(1)` does: the
  routine takes no named argument. The same goes for `append`, `unshift` and
  `prepend`.
- `let` and `temp` of an undeclared variable, and an invocant marker in the
  signature of an anonymous `sub`, are refused at compile time.
- `.List` of a lazy array throws `X::Cannot::Lazy`.
- `$*THREAD.name` is `Initial thread` in the initial thread.
