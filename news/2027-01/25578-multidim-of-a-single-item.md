# `%h[0;0]:exists` and the other adverbs see a single value as a list of one

- `:exists`, `:k`, `:v`, `:p` and `:kv` of a subscript with several dimensions, on a hash, a number, a pair or an object that is no list: `%h[0;0]:exists` is `True`. `$pair[0;0]` is the pair.
- `:delete` from such a value is refused ("Can not remove elements from a Hash"); on an object with its own `DELETE-POS` it calls that.
- `@a[0;0]:k($condition)` no longer dies on the condition.
