# Assignments through call results and Proxies reach their container

- `$o.m = v` on a method that is not `is rw` now runs the method and stores into
  what it returned, or refuses the value by name: "Cannot modify an immutable
  Int (3)". `$o.?missing = v` says "Cannot modify an immutable Nil value".
- `Pair.new('a', my $v = 3)` and `\(my $w = 4)` hold the declared variable, not
  a copy.
- `my $r := (l() += 3)` binds the container that the call returned, and
  `(l() += 3) = 9` assigns to it.
- `push` and `append` on a `Proxy` that fetches an undefined value create the
  Array, also on an element of it.
- `%h.AT-KEY('a')++` creates a missing entry, and `.AT-KEY` / `.AT-POS` can be
  assigned to on a class that `is Hash` or `is Array`.
- `$t [&infix:<~>]= 'k'` and `$t [&(&f)]= 'k'` parse.
- `$y += do { $x = 20; 1 }` reads `$y` after the right side when `$y` is bound
  to `$x`, and so does `@a[0] += do { @a[0] = 20; 1 }` (#23611).
