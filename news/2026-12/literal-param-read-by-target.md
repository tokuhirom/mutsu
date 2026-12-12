# Literal parameters are recognised by their target, not their placeholder name

A literal-value parameter (`sub f(1)`, `multi f(0)`) executes under the placeholder name
`__literal__`. Three runtime consumers still recognised one by comparing that name: the `MAIN`
usage line, the role-parameter resolution that turns `role R[Foo]` into a literal when `Foo` names a
constant, and `Parameter.raku`'s decision not to print a `where` clause for the literal's own
constraint.

`SigParam` now carries the parameter's `ParamTarget`, as `ParamDef` already did (ADR-15761). The
usage line reads `ParamDef::is_literal`, the role resolution builds the literal through
`ParamDef::make_literal`, and a `Parameter`'s attributes record whether it is a literal for the
renderer. Outside `src/ast.rs`, no runtime, value, compiler or VM code spells `LITERAL_PARAM` any
more. Behaviour is unchanged. #21310 tracks the placeholder name that `.name` and `.raku` still
show.
