# `cmp` of Pairs and Hashes compares their values, not their text

- `(a => 2) cmp (a => 10)` is `Less`; it was `More`, because the pairs were
  compared as strings. The same goes for `before`, `after`, the infix `max` and
  `min`, and pairs inside lists. (`.sort` and `.max` of pairs were right.)
- A `Hash` or `Map` beside another one, or beside a list, is compared pair by
  pair: `{a => 2} cmp {a => 10}` is `Less`, also in `.sort` and `max`.
- `Duration.new(1).isa(Cool)` and `now.isa(Cool)` are `True`.
- The `Supply` of a text handle counts graphemes, so `.Supply(:size(1))` no
  longer splits a letter from its combining marks.
- `IO::CatHandle.new(@files.lazy)` reads the files; it read nothing.
