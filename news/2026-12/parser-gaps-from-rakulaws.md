# More of the syntax RakuLaws uses parses

- A sub named like a statement can be called in a condition: `if with(1) { ... }`.
- `.="$name"()`, `.=&code`, `.*"m"()` and `.+"m"()` work on the topic.
- `f(@a = 1, 2, 3)` assigns the whole list, also for `%h = ...` and for a slice.
- `quietly { ... } + 1` and `sink { ... } // 1` end the prefix at the block.
- An infix declared `is looser(&infix:<**>)` or `is equiv(&infix:<**>)` no longer binds inside the
  exponent: `2 ** 3 op 1` is `(2 ** 3) op 1`.
- `一` is a letter, not the number 1, so it can name a sub. An undeclared routine with a non-ASCII name
  is now reported instead of being read as a string.
- Version literals take `_` and non-ASCII letters (`v1.2._.01`), and `v1.2+.plus` calls a method.
- `last'x`, `not'x` and `so'x` are ordinary names.

(#23521)
