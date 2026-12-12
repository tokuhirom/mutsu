# A `cmp` comparator block orders numbers numerically

`.sort` compares `{ $^a cmp $^b }`, `{ $^b <=> $^a }` and `{ $^a.key cmp $^b.key }` inline, without calling the block. The `cmp` form compared the two values' strings, so `(10, 9).sort({ $^a cmp $^b })` came back `(10 9)` and negative numbers sorted backwards. The `cmp` operator compares numbers numerically, and the inline form now uses the same order as the default `.sort`. Elements that need a dispatched `cmp` (a Proxy, a class with its own `Str`) still call the block.

The shape check also looked only at the first expression statement of the block, so `{ @seen.push: 1; $^a cmp $^b }` was taken as a bare comparison and its first statement never ran. A block now takes the inline path only when the comparison is its whole body.

Algorithm::NaiveBayes ranks classes with `%res.sort({ $^b.value cmp $^a.value })`. Its `t/01-basic.t` passes 23/23, as on rakudo (#21243).
