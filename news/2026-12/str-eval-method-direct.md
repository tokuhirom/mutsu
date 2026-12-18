# `$str.EVAL` calls EVAL directly

A method call `$str.EVAL` on a plain string used to try every built-in method probe, give up, and
then go through the general method entry and the receiver's class chain before it reached `EVAL`.
That cost about as much as the parse of a short expression, once per call. It now calls `EVAL` at
once, unless the program declares its own `EVAL` method for the string (an `augment`, a role mixed
in, a `.wrap`), which still wins (#22586).
