# Errors of a missing block, parameter or operand say what rakudo says

A compile error now names the missing part, and points at it, where mutsu used
to guess something else:

- A `{` that is never closed is a `Missing block` at the end of the file
  (`say { 1`, `my $x = { 1`, `[1].map({ 1`).
- A signature without a block is a `Malformed parameter` right behind the last
  parameter (`for 1 -> $a;`, `my $x = -> $a`), and `CATCH`, `CONTROL` and
  `QUIT` followed by a statement are a `Missing block`. `QUIT say 1` was
  accepted before.
- `say 1 <> 2`, `say 1 == ;` and `(1 ?? 2 : 3)` have a message of their own in
  place of a list of everything that could stand there.
- An error in a conditional is shown at its `??`, and an undeclared variable
  behind the operator in front of it (`say 1 +⏏ $x`).
- `for $x (1, 2) { }` is recognised as Perl code; `for my @x (1, 2) { }`, which
  Perl does not have, is a `Missing block`.
