# EVAL of an expression skips the work for declarations

`EVAL` of a source that only computes something from what is around it
(`$x + 1`, `@a[0].abs`, `f($n)`) no longer lifts phasers, scans for leaked
lexicals or runs the checks of declarations: there are none in it. The checks of
the variables and routines it names are the same as before.

Statements and terms that start with `$x`, `@x` or `%x` also no longer try the
parsers of words, numbers and strings first, in any program.
