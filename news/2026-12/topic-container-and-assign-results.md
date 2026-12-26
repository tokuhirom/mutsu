# A closure's `$_`, assignments as operands and zip rows keep the container

- A block that ends in `$_` hands out the container of the `given` / `with`
  topic around it also when that is in a routine: `given $x { my $cb = -> { $_ }; $cb()++ }`
  in a sub wrote nothing (#24646).
- `(a += 1) + (a += 1)` over a sigilless `\a`, and over an element
  (`(@a[0] += 1) + (@a[0] += 1)`), adds what the container holds at the end, 6
  for 1. A list element `(a += 1)` holds the container.
- The rows of `[Z] @a` and `@a Z @b Z @c` hold the elements' containers.
