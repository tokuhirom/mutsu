# Writes reach the variable behind `(do $r)`, `($r if $c)` and `($c ?? $r !! $s)`

- `(do $r)<b> = 2`, `(@a[0] if 1)[1] = 2`, `(try %h<x>).push(3)` and
  `($c ?? $r !! $s).push(3)` create the Array or Hash in the variable or element
  the statement answers. They died with "Cannot modify an immutable 'Any' type
  object". A bind, a loop and an `is rw` argument through such an operand work
  too.
- `(do { f(); $r })<a> += 1` runs the block once.
- `$_` counts as a variable there: `my $q := do { $_ }`, `($_ if $c)++`.
- `my @b := (@a[0, 1])` binds the containers of the elements, as it did without
  the parentheses.
- `my $q := $r; $q<a b> = 1, 2` and `sub f($x is rw) { $x<a b> = 1, 2 }` create
  the Hash in the variable behind the name. The values were lost.
