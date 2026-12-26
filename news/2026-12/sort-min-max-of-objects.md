# `max`, `min`, `minmax` and `sort` order objects by their own `Str` or `Bridge`

`@v.max` of objects whose class has a `Str` answered the last one, whatever
their strings, and `.sort` left objects that do `Real` unsorted. They are
ordered by `cmp` now, also inside lists and pairs, as hash keys and as the keys
a `:by` or a sort block answers.

`%h.max(:k)` and the other adverbs ask for the extremal *values* of a Hash, as
in Rakudo; they answered the greatest key.
