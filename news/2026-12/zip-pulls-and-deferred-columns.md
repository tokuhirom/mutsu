# `zip` of a finite `.map` and an endless list is no longer empty

`zip((1..2).Seq.map({ $_ }), 1..*)` gave no rows: a `.map` whose block had not run yet counted as an
empty column. It now gives the two rows, as `Z` already did.

`Z` and `zip` also read every column once in the round that ends the zip, as rakudo does, so an
endless source with side effects is read as often as there. A `Set`, a `Bag` or a `Mix` in a `$`
variable is one item to both, not the list of its pairs.
