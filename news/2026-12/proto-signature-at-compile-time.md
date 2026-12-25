# A call its `proto` cannot take is refused at compile time

`proto f(Int $x) {*}; multi f($x) { ... }; f("a")` is now the compile-time
`X::TypeCheck::Argument` Rakudo reports, "Calling f(Str) will never work with
signature of the proto (Int $x)", and nothing in the program runs. mutsu found
this out when the call was made, and missed it in a closure or an `EVAL` that
called a family declared in a block or a routine (#24135).

- The call is judged by the `proto` its scope sees, before the candidates.
- A call in an `EVAL` is also judged by the `sub`, `multi` or `proto` around the
  `EVAL`.
- An interpolated string (`f("x$y")`) counts as a `Str`.
- A `proto` parameter with a default or `is rw` no longer refuses a literal,
  as in Rakudo.
