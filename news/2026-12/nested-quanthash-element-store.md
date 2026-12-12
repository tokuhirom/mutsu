# A chained subscript store into a SetHash entry works

`my %holder = s => $set; %holder<s><e> = True` died with "Type SetHash does not support associative
indexing", although `$set<e> = True` worked (#21240). The chained-store path treated the inner
entry as a plain container and refused any QuantHash.

A mutable `SetHash`/`BagHash`/`MixHash` entry now takes the store as its own element store: the
weight is coerced as a direct store coerces it (truthiness, an Int, a Real; a zero weight removes
the key) and written into the shared node, so `$set` sees it too. An immutable `Set`/`Bag`/`Mix`
entry refuses it with `X::Assignment::RO`, as on rakudo.
