# `val` converts the elements of a list

`val(("1", "2"))` gave the strings back. It now answers a List of allomorphs,
as `val("1", "2")` does, keeps a Slip a Slip, honours `:val-or-fail`, and warns
about a value that is no string. `minmax($range, :by(...))` reads a Range held
in a `$` variable.
