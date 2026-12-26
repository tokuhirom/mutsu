# Elements handed out by a method, and stores through `OUR::`

- `$c.at($obj) = 5`, where `method at($x) is rw { %!d{$x} }` answers an element
  of an object hash, stores under the object and not under its string. The
  store now always goes through what the method answers (#24459).
- `temp %h{$obj}` and `let %h{$obj}` restore the element of an object hash
  (#24458).
- `OUR::<$x> = 7` and `$OUR::x = 7` without an `our $x` store in the running
  package, so `$GLOBAL::x`, `$P::x` and a later `our $x` see the value. They no
  longer change a lexical `$x` (#24462).
- `f(3, 4) = 5`, where `sub f(*@x) is rw { @x[0] }`, dies with
  `X::Assignment::RO`: the call passes only bare values, and so the result is
  one (#24449).
