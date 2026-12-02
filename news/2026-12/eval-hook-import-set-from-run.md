# EVAL's CHECK-time checks read a hook module's imports from its run

An `EVAL`'d unit runs its top-level `use` of a `sub EXPORT` hook module
before the CHECK-time validation. The type and name checks still predicted
that module's import set from its source, though: every literal key in the
hook counted, whether or not the hook returned it for this `use` (#13441).
So `EVAL q[use M; sub f(Opt $x) { }]` was accepted when `M`'s hook returns
`Opt` only for some arguments.

The checks now read the import set of a hook module that the pre-run already
ran from the run itself: the maps the hook returned, plus the module's export
stashes. Such a parameter type is `X::Parameter::InvalidType` and such a term
is `X::Undeclared::Symbols`, as on rakudo, before any statement of the unit
runs.
