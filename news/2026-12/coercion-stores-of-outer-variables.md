# Failures and conversions of assignments to outer variables

- `my Int() $v = 2; sub f { $v ~= "1" }` stored the string `"21"`. The result is
  converted now, as it is without the sub.
- `sub f { $v = "abc" }` with the same variable stores the Failure of the
  conversion, as Rakudo does. It died before.
- `try { $v div= 0 }` in a sub leaves `$v` alone. It stored the Failure.
- The statement `1 && ($v = failing())` does not throw the Failure that it has
  just stored; nor do `($v = failing())`, `do { $v = failing() }` and `@a[0];`.
