# `EVAL` sees `$?ROLE` and `$?CLASS` only where a type encloses it

`$?ROLE` and `$?CLASS` are lexicals of a role or class body. An `EVAL` in a sub that a role's
method calls is not lexically inside the role, so rakudo raises `X::Undeclared` for its `$?ROLE`.
mutsu's EVAL undeclared-variable scan exempted every `?`-twigil name and let it read as `Nil`
(#16099, the last open case of that issue).

The scan now judges `$?ROLE` and `$?CLASS`. Each counts as declared when the snippet declares the
type itself, or when the code around the `EVAL` binds it: a method, a block or sub nested in one,
or the type body that is running. `t/oo/role/eval-role-class-compile-time-variables.t` pins the
cases against rakudo.
