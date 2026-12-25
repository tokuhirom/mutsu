# A block that ends in a subscript hands back the element's container

- `$x[0]` and `$_[0]` of a value that is one item are the variable itself:
  `@a.map({ $_[0] })` answers containers that write to `@a`, and
  `{ $x[0] }() = 6` sets `$x` (#24232).
- So does a block that ends in a slice, `*-1` or a chain: `{ @a[0, 1] }()[0] = 9`,
  `{ @a[*-1] }() = 9` and `{ %h<a><b> }() = 1` write to the array or the hash.
- An assignment to a call that answers a Failure throws what it failed with.
- An array assignment, `.join`, `.Array` and the coercions to a set or a hash
  read each `Proxy` that `map` or `gather` answers before the next element is
  made: `my @a = (^3).map({ $v = $_; $proxy })` is `[0 1 2]`, not `[2 2 2]`
  (#24237).
