# A BagHash keeps its identity

- A write through `.values`, `.pairs` or `.kv` of a SetHash, BagHash or MixHash
  reaches every variable that holds it; it replaced the object in one of them.
- `.WHICH` of a mutable QuantHash is an `ObjAt` that a store leaves alone, and
  `===` compares the object. It was made from the elements, so
  `%seen{$bag-hash}` was lost after `$bag-hash<a> = 5`.
- `$bh.BagHash` is `$bh` itself, as in rakudo (likewise `SetHash`, `MixHash`).
- `@a[0]<k> = 7` stores into a BagHash held by an array (#23278).
