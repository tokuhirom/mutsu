# The block of a `while COND -> Type $x` loop keeps its `state` variables

- `while COND -> Int $x { state $n = 0; ... }` made a new block on each pass, so `state` and
  `once` started over. The block is made once for the loop. The same holds for `-> $_`,
  `-> $x where ...`, `-> *@x`, `-> $x, $y?` and the `repeat` forms, and
  `do while COND -> Int $x { ... }` collects its values.
- `do while COND { f() }` collects what `f` answers in each turn, also when that is a variable.
- `{ $y := ...; $_ = 12 }` stores into the `$_` around the block.
- `given 1..3 -> $_ is raw { $_ = 8 }` and `$_ := @a; $_ = 8` die, as other stores into a value do.
- `while COND && %h<k> -> $x is raw { $x = 9 }` stores into `%h<k>`.
- `while (my $j = f()) < 3 { ... }` declares `$j` once: it is there after the loop, and a closure of
  the body holds that one variable. A `$_ := $x` inside a `given` ends with the `given`.
- An untyped `is copy` parameter of a block is a `Mu`, not an `Any`: it takes a Junction.
