# Errors inside `gist`, `Str`, `raku` and `sink` are no longer dropped

When `say`, `print`, `put`, `note` or the `.raku` of a container called a
method of the program and that method died, mutsu dropped the error and printed
a made-up text (`A<19>`). The error now reaches the program, as in Rakudo. The
same goes for a `sink` method that dies and for an `EXISTS-KEY` that calls a
missing method (#24236).

A `multi method gist(Int $x)` (or `Str`, `raku`, `clone`) no longer hides the
built-in candidate from a call without arguments.
