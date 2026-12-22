# Compile-time code that calls a `sub` declared further down

`BEGIN { f() }; sub f { }` and its relatives -- a `constant` or `enum` value, a
trait argument, a role argument, a `use` argument, a file's own trait handler
-- now fail as Rakudo's do. `f` is reported as undeclared, and an exception
that leaves a BEGIN block carries Rakudo's type and message
(`X::Comp::BeginTime`, "An exception X::AdHoc+{X::Comp} occurred while
evaluating a BEGIN") with the inner exception, line and file. Taking `&f` that
early reports "Could not find a compile-time-value for lexical &f". The same
checks apply in a module and in `EVAL` (#9927).

An error in a `BEGIN` block or an `EVAL` statement of a class body is no longer
dropped: `class C { EVAL q[die "x"] }` dies. A `has` that such an `EVAL` declares is
accepted, as in Rakudo, and adds nothing to the composed class.
