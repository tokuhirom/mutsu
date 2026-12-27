# Containers that are changed in place or hold themselves

- `.classify-list` and `.categorize-list` fill the hash they are called on, so a
  bound name, a closure or an attribute sees the entries, and answer that hash.
- `%bag{*}:delete` on a `BagHash`, `SetHash` or `MixHash` removes every element
  and answers the weights. It used to answer 0 and remove nothing.
- `%bag »+=» 1` changes the weights of a `%` variable, an attribute and every
  other holder. On a `Bag`, `Set`, `Mix` or `Map` it throws
  `X::Assignment::RO`.
- `@a[0..*]:delete` no longer dies with an internal error.
- The adverbs of a subscript check the key type of an object hash, and
  `@a[*-9]++` before the first element throws `X::OutOfRange`; it was ignored.
- An array or a list that holds itself no longer overflows the stack when it is
  returned from a block, and `.Str`, `~~` and `cmp` of such containers finish
  where they did not.
