# Assigning through a slice indexed past its end is X::Assignment::RO

`@e[0..1][5] = 7` indexes the two-element slice `@e[0..1]` past its end. That position names no element of `@e`, so rakudo dies with `X::Assignment::RO`, "Cannot modify an immutable List ((1 2))". mutsu silently did nothing.

The chained element store now raises the same error on the slice's List of selected values, for an Array, a List and a hash slice. An index within the slice still stores into the selected element (#19993, following #19890).
