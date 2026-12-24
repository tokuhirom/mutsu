# A class returned by EVAL keeps its roles

A class, a mixin or a closure that leaves an `EVAL` still composes the roles the
`EVAL` declared with `my role`: their `BUILD` and `TWEAK` run, `.^roles` lists
them, and `5 but R` keeps its methods. The roles were dropped when the `EVAL`
ended.
