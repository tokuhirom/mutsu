# `say` and `print` go through a wrapped `gist` or `Str` of a built-in type

- `Int.^find_method("gist").wrap(...)` changed `3.gist` only. `say 3`, `note`,
  the elements of `say [1, 2]` and of a hash or a pair now use the wrapper, too.
  The same holds for `put` and `print` after a `.wrap` of `Str`.
- A `.wrap` of a method that an enum has from `Enumeration` (`gist`, `Str`,
  `key`, ...) works, and reaches the values of that enum only.
