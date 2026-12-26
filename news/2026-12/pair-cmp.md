# `cmp` of Pairs and Hashes compares their values, not their text

- `(a => 2) cmp (a => 10)` is `Less`; it was `More`, because the pairs were
  compared as strings. The same goes for `before`, `after`, the infix `max` and
  `min`, and pairs inside lists. (`.sort` and `.max` of pairs were right.)
- Two hashes, and two Sets, Bags or Mixes, are compared pair by pair in the
  order of their keys: `{a => 2} cmp {a => 10}` is `Less`, also in `.sort` and
  `max`. So is a hash beside a list.
- `Duration.new(1).isa(Cool)` and `now.isa(Cool)` are `True`.
- The `Supply` of a text handle counts graphemes, so `.Supply(:size(1))` no
  longer splits a letter from its combining marks.
- `IO::CatHandle.new(@files.lazy)` reads the files; it read nothing.
