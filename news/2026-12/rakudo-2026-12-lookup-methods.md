# RakuAST lookups answer their value, as in Rakudo 2026.12

The methods Rakudo 2026.12 added to RakuAST (#24872, #24873):

- `category` of an operator node (`infix`, `prefix`, `postfix`, `postcircumfix`, `circumfix`).
- `num-traits` of a declaration.
- `resolved-value` of a lookup: `'1 + 2'.AST.statements[0].expression.infix.resolved-value` is
  `&infix:<+>`. For this `Str.AST` now resolves every lookup of the tree it hands out; only regex
  assertions were resolved before. `is-resolved` and `resolution` answer from it too, also on
  assignments, array and hash composers, `x⁵` and `$x.&name`, which had neither.
- `OperatorProperties.sym-for-name` and `category-for-name`. A precedence is shown as `"t@="`,
  without a backslash.

Two bugs came up on the way:

- A program's own `sub first`, `sub grep`, `sub undefine` or `sub return-rw` was not called from
  inside its own body, and neither it nor an own `sub map` from code ahead of its declaration:
  the core routine ran instead when the last argument was a scalar.
- `&circumfix:<[ ]>`, `&circumfix:<{ }>` and `&circumfix:<:{ }>` were `Nil`, and the last two could
  not be called by name.
