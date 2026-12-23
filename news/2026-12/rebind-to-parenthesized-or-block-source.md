# `$x := (my $q = 5)` binds the declared variable

Rebinding a variable that was declared earlier now binds the container its source
names when that source is in parentheses, is a declaration, an `is rw` accessor,
or the last expression of a block: `$x := ($s)`, `$x := (my $q = 5)`,
`$x := $obj.attr`, `$x := do { my $q = 5; $q }`. Before, `$x` got only the value,
and `$x = 9` died with "Cannot assign to an immutable value". `my $x := do { ...;
$s }` had the same problem, and `++` on a variable holding `my $ = 7` started from
0 ([#23236](https://github.com/tokuhirom/mutsu/issues/23236)).
