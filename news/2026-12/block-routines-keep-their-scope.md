### A block's routine keeps its own scope, however it is called

- The parameter of a `for` block no longer replaces a variable of the same
  name that a sub or closure outside the loop reads:

  ```raku
  my $x = 'outer';
  sub read { $x }
  for 'loop' -> $x { -> { say read() }() }     # outer, was loop
  ```

- A `where` clause of an `is rw` candidate works when the family is called
  through a code variable (`my &g = &pick; g(@list)`).
- A write through an `is rw` sub that returns a captured `Proxy` reaches its
  `STORE`, also from a closure.
- A `constant` refuses a write from a sub whose caller has a parameter of the
  same name.
- A block called where it is written (`{ step($n) }()`) hands its variable to
  an `is rw` parameter; the write was lost.
- An undefined variable that a closure hands to a sub's `\x` parameter can be
  assigned through it, and `X::Assignment::RO` names the type object an element
  store into a typed read-only parameter cannot modify.
