# Hashes whose values are Bags or Sets

- `my Bag %h; %h<a> = bag(1)` stored the value under another key, and `%h<a>`
  answered `(Bag)`. The same held for `Set`, `Mix` and the mutable ones.
- `$o.h<a> = Map.new(...)` works for `has Map %.h`, and a hash can be stored in
  `has %.h{Int}` through the accessor.
- `@a»++` that stops at an element of the wrong type keeps the elements before
  it stepped, as in Rakudo.
