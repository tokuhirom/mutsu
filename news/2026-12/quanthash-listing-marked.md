# The listing of a `BagHash` is known by a mark

- `my @p = ($baghash.list[0],)` keeps the pair that writes the weight, also
  when the bag has one key. The number of items decided before.
- `my $l = $b.list; $b<new>++; my @p = $l` holds plain pairs, and so do
  `$b.list.rotate`, `$b.pairs.List` and `$b.pairs.Array`.
