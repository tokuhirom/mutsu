# `.zip` of `supply` blocks hands on their errors

- When a `supply` block under `.zip` or `.zip-latest` dies, the `quit` block of
  the tap gets the exception. Before, the error left `.zip` itself, and no tap
  was made. The blocks now also run once for each tap, not when `.zip` is
  called.
- `emit |@values` in a `supply` block passes the values on; the slip was
  dropped, and the block died with "Too few positionals".
- An error without an exception object of its own reaches `quit` as an
  `X::AdHoc`, not as a string (#25675).
