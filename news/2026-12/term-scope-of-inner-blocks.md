# A constant or enum key is seen only where it is in scope

`{ my constant Unseen = 3 }; say Unseen` is now refused as an undeclared
routine, as are the keys of a `my enum` of another block. A `constant` or `enum`
of an inner block without `my` belongs to the package and is seen after the block.
