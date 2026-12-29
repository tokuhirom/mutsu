# Slips in list declarations, and keys of lists in chained stores

- `my ($x, $y) = $s, 3` spreads a Slip that `$s` holds, as a list assignment to
  an array does: `$x` and `$y` get its first two items (#25484). The Slip went
  into `$x` whole. The fast path for plain items stays.
- A chained store that steps into a list by key (`$list<a>[1] = 3`,
  `@rows[1]<x>[1] = 9`) is refused with "Type List does not support associative
  indexing". It did nothing, or wrote to another element of the list.
- `@o.tail[0] = 9` and `f()[0] = 9`, where the call answers a hash, assign the
  container the hash came in, and any other index is out of range. A key `0`
  was added to the hash before.
