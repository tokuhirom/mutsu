# `++` and `--` step from what the variable holds

- An enum value counts as its number: `enum E <a b c>; my $x = c; $x++` gives
  `3`, where it gave `1`. An enum of strings steps to its next value.
- A value that has no `.succ` (`Version`, `Range`, `Set`, `Regex`, a routine) is
  refused with "No such method 'succ'" instead of becoming `1`.
- `my Rat $x; $x++` and `my Complex $x; $x++` are type errors, as in Rakudo: the
  first step of an undefined variable is the `Int` 1.
- `5 but role { method succ { … } }` steps as the `Int` it is.
