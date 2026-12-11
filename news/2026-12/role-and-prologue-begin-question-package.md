# `$?PACKAGE` in a role body BEGIN and a prologue class body BEGIN

A `BEGIN` written in a role body now names the role as `$?PACKAGE`, as rakudo
does: `role R { BEGIN say $?PACKAGE.^name }` prints `R`, not `GLOBAL`. The
parser tracks the role bodies it reads next to the package path, so the
parse-time run compiles the `BEGIN` in the innermost package or role around
it; a type declared in a role body is named under the role (`A::N::C`).

A class body `BEGIN` that the unit's prologue runs (because a prologue effect,
such as a role the parse does not compose, comes before it) names its class
too. The class body's declaration chunks were compiled with the scope around
the declaration as their package for `$?PACKAGE`; they now use the class
itself. That also fixes `$?PACKAGE` in a `sub` declared in a class body, which
named the outer package.

Closes #20998. The role body `BEGIN` that stays in the prologue still runs per
composition (#21001), and a nested package's parse-time `BEGIN` can lose its
write to a unit variable (#21002).
