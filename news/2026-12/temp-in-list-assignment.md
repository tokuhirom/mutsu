# `temp` in a list assignment, and lists bound to a sigilless name

Comparing about 1,150 list assignments and list declarations with Rakudo found
these differences, now fixed.

- `(temp $x, $y) = 5, 6` assigns both and restores `$x` at the end of the block;
  elements, attributes, arrays and `let` work the same. It was refused before.
- `my (\a, $b) := [1, 2], [3, 4]` binds the array itself, so `for a { }` runs
  over its elements. It ran once, over the whole array.
- `my $r = (@y[^3] = @source)` with a shorter `@source` shows the default of the
  missing elements (`Any`, or the declared type), not `Nil`.
- A List assigned to a hash slice (`%h<a b> = (3, 4), 5`) is one item there, as
  it is when assigned to a single key.
- The value of `($x, *, $y) = 1, 2, 3` includes the `*`.
