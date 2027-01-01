# Module routines that write a file's variable are faster

A routine imported from a module and called without arguments (`use M; inc`)
always took the general call path, even for a body that only reads a variable.
It now takes the path a routine of the same file takes.

`$x++`, `--$x`, `$x = ...` and `$x += ...` on a `my` of the file looked the
variable up by name for each of their steps: the readonly check, the read, the
declared type and the write. They now find it once and work on its container.

`UNIT::name` in a module's sub is now always the module's own `my class name`.
With parameters it could be an undefined type object of that name, and when the
program that used the module had its own class `name`, it was that class.
- Once a program has started a thread, `@a[^3;1] = …` locks the rows it selects
  and no others: about five times faster over an array of 1,000 rows.
