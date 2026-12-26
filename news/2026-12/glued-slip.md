# `?|1`, `my ($a, $_)` in a sub, and the place of a `do...while` error

- `|` may follow a symbolic prefix in front of any term: `?|1`, `+|"5"`, `~|1`
  and `+|:16<ff>` parse. Only `+|@a` and similar forms did.
- `sub f { my ($a, $_) = 1, 2 }` runs, with the "Redeclaration of symbol"
  worry, as it does for `$/` and `$!`. The whole program was refused. The
  marker of the worry stands before a variable that the scope has by itself.
- The "Unsupported use of do...while" error points behind the condition, and
  an error in the condition is reported first.
