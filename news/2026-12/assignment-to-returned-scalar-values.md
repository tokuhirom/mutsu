# Assignment to a returned value

- `my $v = [1, 2]; sub f { $v }; f() = 9` is refused, as in Rakudo: the routine answers the value of
  the Scalar. It used to replace the elements of the Array.
- `f().map({ $_ = 9 })` over a List of plain values that a routine returned is refused. The
  assignment used to go nowhere.
- `@a.rotor(2).map(-> $r { $r[0]++ })` and callbacks that go over the row themselves
  (`@a.rotor(2).map({ .map({ $_++ }) })`, `for .list { }`) write the array. They died.
- `sub f(+x) { }` refuses an unexpected named argument.
- `for ((1, 2),) -> ($a is rw, $b) { }` is refused: the item has no container. The loop ran and lost
  the assignment to `$a`.
