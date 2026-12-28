# Bindings and names after the statement that made them

- `class B { my $x; $x := 5; method m { $x = 3 } }` refuses the assignment, as
  it did for `my $x := 5`.
- `my $x := $_ given 5; $x = 3` is refused.
- `{ my &foo = { 1 } }; enum E <foo>; say foo` prints `foo`. The word was still
  read as a call of the ended block's routine.
- `for 5 -> $x is copy { sub g { $x++ }; g; say $x }` prints 6. A named routine
  in a block wrote a copy of the block's `is copy` parameter.
- `sub f($x) { undefine $x }` refuses the read-only parameter, and `undefine` of
  an own typed variable leaves its type object, in a sub that runs specialized.
- `{ my &g = sub { 3 } }; say g` fails with "Undeclared routine", as rakudo does,
  not with "Unknown function".
