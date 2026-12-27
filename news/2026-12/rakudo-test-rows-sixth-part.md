# More rows of Rakudo's own tests, sixth part

- `(* > 1) xx * - 1` repeats the finished code: the whole has one parameter.
- `* xx * - 1` and `* - 1 xx *` are WhateverCodes of one parameter.
- `$_` in a pointy block inside a WhateverCode (`*.map(-> $x { $x + $_ })`) is
  the outer topic.
- `supply { emit EXPR }` quits when the expression answers a `Failure`.
- A `QUIT` phaser called by hand answers `Nil` when it handled the exception.
- `my sub take` and `my sub return` shadow the statements of these names.
- A number on the right of `~~` reads an object through its own `Numeric`; one
  that dies does not match. `("abc" but "shown") ~~ "abc"` compares the string.
- `<word> ** { 0..1 }` in a rule backtracks.
- A hash in `/ <$h> /` or in the array of `/ <@a> /` is `X::Syntax::Reserved`.
- A call with a parameter typed by a subset is refuted at compile time.
- `Metamodel::DefiniteHOW` and the other classes of the metamodel type variables
  and parameters, and `DefiniteHOW.new_type` makes `Int:D` and `Int:U`.
- `callsame` in a method called as a function (`$m($obj)`) finds the next method
  through the class of its invocant, or answers `Nil`.
