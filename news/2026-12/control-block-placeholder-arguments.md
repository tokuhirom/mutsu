# Placeholders in the block of a control statement are its parameters

The block of `if`, `unless`, `else`, `with`, `given`, `while` and `repeat` gets
the value the statement tested, and `$^a` in it is now a parameter in every
respect (#24057):

- `if 0 { } else { $^a }` and `unless 0 { $^a }` give `0`, the value that was
  tested, and no longer `True`.
- `{ say @_ } given 5` is the same as `given 5 { say @_ }`; so for `if`,
  `unless`, `with` and `without`.
- `given 5 { $^a; $_ }` leaves `$_` alone, as `given 5 -> $a { $_ }` does.
- `if $v { $^a = 7 }` is refused: the parameter is read-only.
- `my $v = [1]; given $v { @_ }` has one argument, the array.
