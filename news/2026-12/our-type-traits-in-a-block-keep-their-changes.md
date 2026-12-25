# What a trait does to an `our` type in a block stays

A `trait_mod:<is>` handler that calls `.^add_parent`, `.^add_role` or
`.^add_attribute` on a class lost its change when the class was an `our` class
declared in a block or a routine: the declaration in place registered the class
again without it. The trait now works on the class that stays (#23411).

The trait of a `module` or `package` declared in a block runs where the
declaration is compiled, and once, not on every entry of the block.

`.HOW` of a `Map` value is the metaobject of `Map`; it was the one of `Hash`.
