# An error in a parameter's default names the line of the signature

A backtrace through `sub f($t = die("y")) { }`, and an uninitialized-value
warning in such a default, reported the line of the call for the frame of `f`.
Both now report the line where the routine is declared (#24260).
