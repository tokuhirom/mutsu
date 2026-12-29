# User `will` traits work on variables and parameters

- `multi sub trait_mod:<will>(Variable:D $v, $block, :$foo!)` now handles
  `my $x will foo { … }`, also for a list declaration (`my ($a, $b) will foo { … }`),
  together with `is` traits, and with a `Parameter:D` for a parameter. It was
  refused as an unknown trait at parse time.
- A `my constant` or `my enum` of a `BEGIN`, `CHECK`, `INIT` or `ENTER` block is
  known in that block only. It used to stay behind, or to be refused as a
  redeclaration of an outer constant.
- A method declared inside an expression statement of a class body
  (`class A { say (method m { 5 }) }`) belongs to the class, and
  `method m { … }(A)` in a class body calls the method it declares.
- `constant T = do { my enum Ty (AA => 3); Ty }` gives `T::AA`.
