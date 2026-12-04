# `for %h.pairs -> (:value(@v))` unpacks the value's elements

A `for` pointy block that unpacks a Pair by its attributes, `-> (:key($k), :value(@v))`,
gave `@v` a single element when the pair came from a hash (`%h.pairs`, `%h.sort`).
Its `.value` is the hash element's itemized `$(1, 2, 3)`, and the parse-time lowering
assigned that item to the array as it stood. The renamed form `:value(@v)` now
flattens the value with `.list`, as the plain `:@value` already did, so `@v` gets
the List's three elements, as in rakudo.

Two remaining differences from rakudo's binding are filed as #20272:

- a non-Positional value is not refused;
- `@v` does not alias the hash's Array.
