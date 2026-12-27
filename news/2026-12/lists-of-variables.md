# Lists of variables, lists of blocks, nested stores through sigilless names

- `.() for @subs; @subs».()` works: a loop over an array of callables used to
  make the next `».()` die. The results of `».()` keep their values when a later
  call changes the variable they came from.
- A block before a comma starts a list: `sub counter { my $n = 0; { ++$n }, { $n } }`
  answers two closures instead of running the first one.
- `S<a><b> = 3` through a sigilless name (`sub f(\S)`, `my \S = $x`) creates the
  levels in the variable or element the name is bound to; it used to die.
- `my $x = 5; $x<a><b> = 1` dies as in Rakudo instead of doing nothing.
- `($p, $q)».attr = 1, 2` assigns the attributes, `($p, $q).Set` (`.Bag`, `.Mix`)
  takes each hash of a variable as one item, and `.invert` and `.trans` accept
  Pairs held in variables.
