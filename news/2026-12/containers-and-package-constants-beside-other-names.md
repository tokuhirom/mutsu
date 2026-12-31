# A module's own variable or constant wins over an outer one of the same name

- `module M { constant $z = 4; our sub f { $z } }; my $z = 9; say M::f` printed
  9: a routine of a module, class or role read, and could change, the variable
  of the same name around the call. The same held for a block in such a routine
  (`{ $z }`, `start { $z }`, `.map({ $z })`) and for what `is rw` or `return-rw`
  hands out. They now use the variable or constant of their own package.
- `my $q := $z`, `$z //= 3`, `my $r = ($z = 3)` and `my $t = $z` with an array in
  such a routine no longer change the caller's variable of the name.
- `class C { my $z = 4; our sub f { $z } }` read an outer `$z` when a routine of
  another module used that one.
- A constant of a package body no longer makes an outer variable of the name
  read-only, and cannot be changed by the package's own routines.
- After the first `start` of a program, several operations lost the containers
  they work on: the type of a `state` variable, writes through `%$h`, `deepmap`,
  the rows of `Z` and `X`, `minpairs`, Captures, the pairs of a hash assigned to
  an array, `.skip` of a shaped array, and the values set in `BEGIN`. They now
  behave as before the first thread (#25760).
- An array that holds itself can be the key of a subscript (`%s{@a} = 1`), and
  `@a.pairs <<+=<< (1,)` leaves the pairs without a partner as they are. Both
  ran out of stack.
