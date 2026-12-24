# `~~ s///` changes whatever container its left side names

`$x ~~ s/a/b/` changed `$x`, but the same match on a parenthesised or computed
left side was silently lost, and so was a match on a variable bound to an
element (#23656).

- `($x) ~~ s/a/b/`, `($x .= uc) ~~ …`, `($y // $x) ~~ …`, `(1 ?? $x !! 2) ~~ …`,
  `(do { $x }) ~~ …`, `(temp $x) ~~ …`, `@a[$i++] ~~ …` and `@a[0][1] ~~ …`
  change the variable or element.
- `sub f($t is rw) { $t ~~ s/a/b/ }; f(@a[0])` changes `@a[0]`; so does
  `my $t := @a[0]`. A `Proxy` runs its `STORE`.
- A left side that is only a value (`f() ~~ s/a/b/`, `@a ~~ …`) dies when the
  pattern matches, and does nothing when it does not.
- The new text is type-checked: `my Int $x = 12; $x ~~ s/1/3/` dies.
- The text is the topic's `.Str`: an undefined variable is the empty string with
  a warning, not `(Any)`, and a class's own `Str` method is called.
- The method of `$o.m ~~ s///` runs once.
