# Defaults and `where` clauses no longer slow the whole call down

A sub whose positional parameter has an expression as its default
(`sub f($x, $y = $x + 1)`) or a `where` clause (`sub f($x where * > 0)`) took
the general binder on every call that needed one of them. The light call now
binds the arguments as for any other sub and runs the defaults and clauses
from left to right right before the body (ADR-23784, step 2). This covers
direct calls and calls through a variable.
