# `OUTER::<$x>` reaches a variable declared further down

- `{ OUTER::<$d> = 5 }; my $d; say $d` prints 5 as in Rakudo. The variable is in its
  scope's pad from the start of the scope, so a store (also from a hoisted `sub`,
  through `$::('d')` or `MY::<$d>`) before the declaration runs reaches it, and a read
  answers its empty value (`Any`, the declared type, `[]`) instead of `Nil`.
- `($x ^^ $y) = 9` and an `is rw` parameter given `$x ^^ $y` write to the operand the
  operator answers. So do `($x or $y) = 9`, `($x and $y) = 9` and a nested `?? !!`.
- `for %h{"a";"b";<c x>} { $_ = 9 }` writes entries and levels that do not exist yet
  instead of dying with "Cannot assign to an immutable value".

(#23567)
