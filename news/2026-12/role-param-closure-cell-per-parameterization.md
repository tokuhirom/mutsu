# A parametric role's attribute default no longer reads another parameterization's argument

A closure in a role method that passed a role parameter to a call
(`method m { @x.map({ f($key-of) }) }`) turned the parameter into a cell in
the role's own package-lexical table instead of the composing class's copy.
The next parameterization's attribute default (`has $!key-of = $key-of`) then
read the previous parameterization's argument. Red's `.Bag`, `.Set` and
`classify` on a projection grouped by a stale derived-table alias and failed
with `no such column: red_projection_N.data_1` (#22449).
