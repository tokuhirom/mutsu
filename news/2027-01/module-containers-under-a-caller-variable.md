# A module's `%h<a> = 1` no longer writes the program's `%h`

When a program had a variable of the same name as one of a module, a package or
a class it used, and a closure or a sub of the program read that variable, the
module's element writes went into the program's: `%h<a> = 1`, `@a[0]++`,
`%h<x><y> = 1`, `$s<p>.push(9)`, `%h{'a'; 'b'} = 1`, `:delete` and, on an `our`
variable, whole assignments too. Nothing was reported. Each name now means the
variable its own file or package declares.

Also fixed on the way: a slice assignment to an `our %h` was lost; the type of
the program's `my Int %h` was checked in stores to the module's `%h`; a closure
or an inner sub of a package read the program's variable in place of the
package's `our` one.

v2.0.0 and v2.1.0 are affected.
