# `zip` and `cross` take an operator's routine in `:with`

`cross(@a, @b, @c, :with(&infix:<->))` passed all three elements to the
operator and failed. It now folds each row by the operator's associativity, as
`zip` does. `&infix:<,>`, `&infix:<Z>` and `&infix:<|>` get the whole row in
one call, also in `.reduce` and `.produce`: `(1, 2, 3).reduce(&infix:<,>)` is
`(1, 2, 3)`. A lone list given to `zip(…, :with(…))` is the list of columns.
