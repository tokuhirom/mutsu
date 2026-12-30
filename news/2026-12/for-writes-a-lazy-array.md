# A loop writes the elements of a lazy array

- `my @v = lazy 1..4; for @v { $_ = 9 }` died with "Cannot assign to an immutable value", and `.++ for @v` found no candidate. The loop reads the array in place now and takes the next element from its source when it gets there, so `$_`, `<-> $x` and `-> $x is rw` are the containers of the elements. An endless source works too.
- An element that the body stores ahead (`@v[2] = 50`) is what the loop sees.
- `@v.list` of a lazy array is the array itself.
- A parameter type is checked in a loop over a lazy source: `for (1..*).map(* + 0) -> Str $x { }` dies.
