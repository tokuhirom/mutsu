# `&?BLOCK` answers in the mainline, in package bodies and in regex code

`&?BLOCK` was `Nil` in the mainline of a unit, in an `EVAL`, in the body of a
class, role, module or package, and in a code block or assertion of a regex. It
is a `Block` there now, as in Rakudo, and calling the mainline's runs its
statements again.

An `INIT` in a bare block that uses `&?BLOCK` ran twice.
