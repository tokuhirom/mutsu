# A role's `AT-POS` on an Array owns its subscripts

`@a does R` and `@a but R`, where the role declares `AT-POS`, now send
`@a[$i]` and the slices `@a[0, 1]` and `@a[0..1]` through the role's
`AT-POS`. Before, the positional index path read the inner array directly.
A role's `AT-KEY` on a Hash already owned its subscripts (#21304). A Range
slice through a role's `AT-POS` is a List, as rakudo's is.
