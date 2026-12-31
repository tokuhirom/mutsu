# A `\h` parameter no longer overwrites what `@v` or `%v` is bound to

Given `my @v := 1..4`, a sub that assigns to its `\h` parameter replaced the
Range with an Array, and `h.append(5)` died but still turned `@v` into one.
Both are now refused and leave `@v` alone, and the same goes for a `%v is Set`
or `is Bag`. A `%v is SetHash`, `BagHash` or `MixHash` takes the assigned list
as it does by its own name. Assigning to a `\h` that names a native array
(`my int @v`) no longer dies with "This type cannot unbox to a native integer".
