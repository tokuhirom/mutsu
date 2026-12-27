# Bindings, constants and names after the statement that made them

- `class B { my $x; $x := 5; method m { $x = 3 } }` refuses the assignment, as
  it did for `my $x := 5`.
- `my $x := $_ given 5; $x = 3` is refused.
- `{ constant C = my $y = 6; $y = 7; say C }` prints 6. The constant followed
  the variable.
- `{ my &foo = { 1 } }; enum E <foo>; say foo` prints `foo`. The word was still
  read as a call of the ended block's routine.
