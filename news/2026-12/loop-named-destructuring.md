# `for ... -> (:$key, :$value)` is an order of magnitude faster and binds the right values

A loop, `given` or `with` whose block takes named parts binds them as Rakudo
does: `for ({keys => 1},) -> (:$keys)` is the element, not the Hash's `.keys`,
and a method of a Pair or an object is no longer taken for a part of it.
