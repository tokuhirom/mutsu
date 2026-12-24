# More mistakes in declarations are found when the program is compiled

- A variable declared twice in one scope is a worry on standard error, as in
  Rakudo: `my $x; my $x` reports `Redeclaration of symbol '$x'`. A parameter
  counts (`sub f($a) { my $a }`), and so do `$_`, `$/` and `$!` where a block
  or routine has them. `no worries` turns it off.
- The kinds of redeclaration Rakudo refuses are errors: `my $x; my ($x, $y)`,
  `my \a = 1; my \a = 2`, `my $x; constant $x = 3`, and a routine that meets a
  `&` variable or parameter of its name (`my &f; proto f {*}`).
- `our $i = 1; { $i; our $i = 2 }` is refused like the `my` form.
- A number of another type than its variable's is refused where it is written:
  `my Int $x = 4.5`, `my Num $x; $x = 4`, `has Rat $.x = 1`. The error
  suggests a type and a spelling that work.
- An undeclared type is refused after `returns`, `of` and the `-->` of an
  anonymous sub, a pointy block and a `proto`, and after `does` and `hides` in
  a class header, before anything runs.
