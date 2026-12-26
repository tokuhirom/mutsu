# `$obj{KEY}` calls the object's own `AT-KEY` for every kind of key

- On a class (or a mixed-in role) with an `AT-KEY` of its own, a key that was `Nil`, a `Bool`,
  a `Complex`, a big `Int`, a `Version`, a `Set` or an itemized list answered `Nil` without
  calling it, and a range of keys was no slice.
- An exception that `AT-KEY` or `AT-POS` throws in a slice is no longer lost.
- `Q.new{2.5}` on a class that takes no keys says so, as `Q.new<a>` did.
- `$bag{"a".."c"}` is a slice, for a `Set` and a `Mix` too.
- `$h{1..2} = 5, 6` on a hash held by a scalar, an attribute or another container stored
  one entry under the key "1 2"; it now assigns to the keys 1 and 2, as `%h{1..2}` did.
- `$h{1, 2} = 5, 6` on an object hash held by a scalar keeps the keys themselves, not their
  text, and checks their type.
