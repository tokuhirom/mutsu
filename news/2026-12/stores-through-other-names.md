# Stores through another name of a typed container

Comparing about 1,000 one-line programs (typed, defaulted and `where`
declarations x kinds of writes) with Rakudo found these differences, now fixed.

- An element that does not exist yet, under a declared type: `my Array[Int] $x;
  my $y := $x[1]; $y = 4` makes the declared `Array[Int]`, also in a closure,
  through a list, a loop topic or an `is rw` parameter. It died before. With
  `my Array of Int @a`, storing through `(@a[0][0], 1)` makes the inner
  `Array[Int]`, and the unwritten element reads as `Int`.
- `$y = Nil` on such an element stores the element type or the `is default`
  value, not `Nil`.
- A container of a coercion type refuses what its type does not take also when
  it is written through an alias, a loop topic or an attribute's accessor
  (`$o.x += 1.5` with `has Int(Str) $.x`), and stores the Failure of a bad
  string instead of throwing.
- `$x &&= Failure.new`, `//=`, `||=` and the other assignment operators as a
  statement store the Failure without throwing it, as `$x = Failure.new` does.
- An undefined value assigned to an element of a BagHash or MixHash counts as 0
  with a warning, and a Failure throws, whichever way the element is written.
