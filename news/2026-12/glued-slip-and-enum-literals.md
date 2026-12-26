# `?|1`, `my ($a, $_)` in a sub, and numbers for an enum variable

- `|` may follow a symbolic prefix in front of any term: `?|1`, `+|"5"`, `~|1`
  and `+|:16<ff>` parse. Only `+|@a` and similar forms did.
- `sub f { my ($a, $_) = 1, 2 }` runs, with the "Redeclaration of symbol"
  worry, as it does for `$/` and `$!`. The whole program was refused. The
  marker of the worry stands before a variable that the scope has by itself.
- A number stored in a variable whose type is an enum of integers
  (`enum C <R G>; my C $c = 5`) is refused at compile time with
  `X::Syntax::Number::LiteralType`, also in code that never runs.
- The "Unsupported use of do...while" error points behind the condition, and
  an error in the condition is reported first.
