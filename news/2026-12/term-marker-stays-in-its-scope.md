# A block's own `\e` and list declarations no longer affect the enclosing scope

- `my (\e, \f) = ...` in a `gather`, `map`, `sort` or regex code block no longer
  makes an enclosing writable `\e` refuse assignments, and a block with a
  writable `\e` no longer makes an enclosing read-only one writable.
- `/ a { my ($x, $y) = 1, 2 } /` no longer overwrites the enclosing `$x`.
