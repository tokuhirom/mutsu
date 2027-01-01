# Module routines that write a file's variable are faster

A routine imported from a module and called without arguments (`use M; inc`)
always took the general call path, even for a body that only reads a variable.
It now takes the path a routine of the same file takes.

`$x++`, `--$x`, `$x = ...` and `$x += ...` on a `my` of the file looked the
variable up by name for each of their steps: the readonly check, the read, the
declared type and the write. They now find it once and work on its container.
No behaviour changes.
