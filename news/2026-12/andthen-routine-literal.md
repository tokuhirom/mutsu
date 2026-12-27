# `andthen` calls a routine literal

`42 andthen sub ($x) { $x + 1 }` is 43. mutsu called a block on the right of `andthen`, `orelse` and `notandthen` with the value before it, but handed back a `sub` or `method` literal uncalled. It now calls those too, as Rakudo does, also in `[andthen]` and `Randthen`. A variable that holds a routine, `42 andthen &f`, is still a value.
