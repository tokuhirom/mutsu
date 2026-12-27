# `my $x` beside a parameter `$x` is that parameter

A plain `my` that repeats a parameter or a variable of its own scope is a worry
("Redeclaration of symbol '$x'."), not a second variable. It made one, so
`sub f($x) { my $x; say $x }; f(1)` printed `(Any)`.

- Without an initializer the declaration does nothing. Its type and traits say
  nothing either: `sub f($x) { my Int $x }` takes a `Str`.
- `= value` assigns to the parameter: a read-only one refuses it ("Cannot
  assign to a readonly variable or a value"), and an `is rw` one or an array
  writes the caller's variable. An `@x` or `%x` that holds a `List` or a `Map`
  is filled anew.
- `my $x += 5`, `my $x //= 5`, a dynamic `my $*x` and the term `(my $x)` follow
  the same rule.
- `:=`, `state`, `our`, a constant, a shape and a `where` still make a variable
  of their own.

The scope pass of the parser finds the earlier declaration and marks the later
one (`VarMarks::redeclares`); `compiler/redeclared_variable.rs` compiles it.
Reported as #24918.
