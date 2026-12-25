# `[[&($f)]] 1, 2, 3` reduces with the routine in `$f`

The routine of a reduction can be any term, as in an infix: `[[&($f)]] 1, 2, 3`, the triangle form
`[\[&($f)]] 1, 2, 3` and `[R[&($f)]] 1, 2, 3` were syntax errors. Their `.AST` has a
`FunctionInfix`, and so has that of `[[&f]]`. A `&`-variable that was given an item
(`my &g = $(&f)`) works as the routine of a reduction and of a hyper operator.

- `&(1; 2)` is `2` and `&(1, 2)` an item, as with `$(...)`; the first was the list `(1 2)`.
- `.= uc` and `.=5` where a term is expected are refused. Only `.=uc` is the topic's method call.
- A call with too many arguments that rakudo leaves to the binder dies with "Too many positionals
  passed; expected 1 or 2 arguments but got 3", not with "will never work with declared signature".
