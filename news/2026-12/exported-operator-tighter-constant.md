# An exported operator's `is tighter(CONSTANT)` holds in the importer

`my constant T = &infix:<*>; sub infix:<pp>($a, $b) is tighter(T) is export`
in a module gave `pp` the default precedence in the unit that imports it
(`2 * 3 pp 4` was `64`, rakudo `68`): the importer learns the operator's
precedence from the export scan of the module's source, which runs no
compile-time loader, so the constant was never evaluated. A term constant
whose initializer is an operator's code reference is now recorded in its
scope as that spelling, and a precedence trait naming it reads it there,
with or without the loader (#21549).
