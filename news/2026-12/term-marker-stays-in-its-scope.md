# A block's own `\e` and list declarations no longer affect the enclosing scope

- `my (\e, \f) = ...` in a `gather`, `map`, `sort` or regex code block no longer
  makes an enclosing writable `\e` refuse assignments, and a block with a
  writable `\e` no longer makes an enclosing read-only one writable.
- `/ a { my ($x, $y) = 1, 2 } /` no longer overwrites the enclosing `$x`.
- A `try { my \e = ... }` block is a scope of its own: the enclosing `\e` (and
  the caller's variable) keeps its value when the code around it dies later.
  `EVAL q[try { my $e = 9 }; $e]` reads the enclosing `$e`.
- `e++` and `e = ...` on a read-only `\e` are refused again in a sub that also
  declares its own `\e` in a nested block.
- `my \b = (@a[1] := $v); b = 4` writes `$v` instead of refusing the store.
- `{ try { if 1 { my $e = 7 } }; $e }` reads the enclosing `$e` again after the
  block, and `my $h := $e` after such a block binds the enclosing one.
