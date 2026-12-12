# A nested `return` under a definite return value returns its own value

A routine with a definite return value (`sub k($x --> 42)`) answers that value
for its own bare `return` and for falling off its end. A `return` nested in an
inner block (`if $x { return }`, a `for`, `do`, `try` or bare block) is the
`return` sub instead, which returns its own argument -- so a bare one there
answers `Nil`, as in rakudo. mutsu answered `42` for both, because the return
signal did not say where its `return` sat (#20539). A method also answered the
definite value for a nested `return 7`.

The compiler now tracks whether a statement belongs to the routine's own block
(a statement modifier such as `return if $x` does; a statement or a `do`/`try`
term that opens a block does not) and, in a routine whose definite value is
not `Nil`, compiles a nested `return` as the non-local return. That signal is
stamped `ReturnOrigin::Nested` -- an inline field of `RuntimeError` that also
replaces the old cold `from_method_return` flag as `ReturnOrigin::Method` --
and the sub and method return boundaries hand its value back instead of the
definite value.
