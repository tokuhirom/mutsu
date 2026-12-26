# `:delete`, `++` and own methods of a class that `is Hash`

- `%k{1, 2}:delete` of a class that `is Hash[Int, Int]` deletes every key of the
  slice.
- `$h<x>:exists:p` answers the pair for a key that exists and `()` for one that
  does not, `$h<x>:!exists:p` the other way round.
- A class's own `DELETE-KEY` and `EXISTS-KEY` are called by the adverbs.
- `%h{$object}++` and the adverbs use the object's `Str` as the key.
