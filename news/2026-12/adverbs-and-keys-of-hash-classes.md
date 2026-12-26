# Subscript adverbs and typed keys of a class that `is Hash`

`$h<a>:p`, `:k`, `:v` and `:kv` on an instance of `class H is Hash { }` answered
`()`; they answer as on a Hash. A class that `is Hash[Int, Int]` finds the
values it stored under an `Int` key. `AT-POS` of a list takes a `Bool`, an
enum value and an `Int` with a role mixed in.

Also corrected:

- `%k{1, 2}:delete` of such a class deletes every key of the slice.
- `$h<x>:exists:p` answers the pair for a key that exists and `()` for one that
  does not, `$h<x>:!exists:p` the other way round.
- A class's own `DELETE-KEY` and `EXISTS-KEY` are called by the adverbs.
- `%h{$object}++` and the adverbs use the object's `Str` as the key.
- A slice store with too few values (`$h<a b> = 1`) stores the element type or
  the `is default` value of the container for the other keys.
