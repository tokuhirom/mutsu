# Native parameters, Junctions in a `for`, and terms that take no adverb

- A native parameter that gets a value of another kind says what Rakudo says:
  "This type cannot unbox to a native integer: P6opaque, Str".
- A call is refuted at compile time when its only argument is a literal that a
  native parameter cannot take (`sub f(int $x) { }; f("a")`), and a native
  variable is judged by the type it boxes to.
- `for any(1, 2), 3 -> Int $a, Int $b { }` runs the block once for each value of
  the Junction, whichever parameter it falls on. A `do for` answers the
  Junction of the answers.
- `::?CLASS:D` and `self:D` as terms, `self :foo`, and an adverb behind the
  bracketed form of a loose infix (`1 [,] 2 :foo`) are "You can't adverb ...".
- `Int(::?CLASS:D)` is a coercion type, and so is what
  `Metamodel::CoercionHOW.new_type(Int, Str)` answers.
