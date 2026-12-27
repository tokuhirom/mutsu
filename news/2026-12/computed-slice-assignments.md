# Assignments through `*`, computed ranges and slices of typed containers

- `%h{*} += 2`, `%h{*} .= Str` and `undefine %h{*}` change every value of the
  hash. They died with "Cannot assign to *".
- `@c[1..*-1][0] = 9`, `@c[1..*][0]++` and `my $r := @c[1..2][0]; $r = 9` store
  into the element of `@c`. The value was lost.
- `$_ = 3 for %o{1, 2}` works for a hash with typed keys, and `f(@c[1.7])`
  passes the element's container to an `is rw` parameter.
- `@c.tail = 4`, `@c.first = 4`, `@c.BIND-POS(1, 40)` and `@c[1;0] = 5` check
  the element type of a typed array.
- A closure that assigns to a captured `%c is BagHash` or a hash with declared
  types keeps the hash's type.
- `%h{("a", "b")}++` is refused instead of adding the key `a b`.
