# A `Nil` in a hash initializer, and checks for `state` and `is default` hashes

- A `Nil` assigned into a hash becomes the hash's default or the type object of
  its value type: `my Int %h = a => Nil` is `{a => (Int)}` instead of dying.
  The same holds for `Hash[Int].new`, `.push` and `.append` (#23288).
- The initializer of a `state` hash, and of a hash with `is default`, has its
  keys and values checked and coerced as in any other declaration (#23288).
- A hash with `is default` that a closure captures keeps the default when the
  whole hash is assigned (#23288).
- Anonymous containers of one expression no longer share a default or their
  elements: in `(my % is default(42) = o => 768), (my % is default(Nil))` the
  second hash is empty, and each of `(my @ is default(3)), (my @ is default(4) = 1, 2)`
  keeps its own default.
