# Element names in warnings, and writes to sorted items

"Use of uninitialized value" now names the element an operand came from in a reduction, a hyper operator, a hyper prefix, `Z` and `X`: `[+] @a` with a hole at the start says `@a[0]`, `($v, 1) Z+ (1, 1)` says `$v`. A zip or a cross over an undefined value did not warn at all before.

A loop may now write the items of a sorted list. `.++ for @a.sort({ $^b <=> $^a })` increments the array's elements, and `.++ for @a.sort(-*)` works on copies, as in Rakudo. Both died before, and so did a write to the items of `.repeated`.
