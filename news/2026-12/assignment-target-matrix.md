# Assignments compared with rakudo for every target and operator

62 assignment targets were combined with 50 operators and run in both
implementations. What differed and now agrees:

- `for %h<x>.values { $_++ }` writes into the inner hash. It used to loop over
  a copy, and only an inner array got the result back.
- `%h<x><a> := @a[0]` and deeper bindings can be written through afterwards;
  `%h<a b> := @a` shares the elements and leaves `@a` alone.
- `$u[1] andthen= 6`, `@$r &&= 7` and the other operators that keep their
  target store nothing, or store where they name.
- `do { my @z = 7, 8 }` answers the array and not the list it was given.
- `my $z := @a` as the last statement of a block no longer changes an unrelated
  variable.
- `@a[0, 1] = %h` assigns the pairs of the hash.
- `my %h = 1..4`, `has %.h` and `$o.h = 1..4` store the pairs a list would
  give, and refuse a range with an odd number of items.
- `@t».succ` on an `Array[Int]` answers an `Array[Int]`.
