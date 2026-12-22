# Clearing an `@` attribute through its accessor takes a fast lane

`$obj.attr = ()` on a public `@` attribute now empties the attribute's
Array in place straight from the VM, instead of going through the general
method-lvalue assignment builtin. The container keeps its identity, its
element type and `is default`, exactly as before; a twiddled `clone` that
still has to detach its copy, a typed attribute whose container does not
carry its type yet, a shaped array, a container-bound slot, a user-defined
accessor and a non-empty value all take the general path unchanged.

Text::CSV runs `$!csv-row.fields = ()` once per parsed row; that statement
cost about 38.6k instructions per loop iteration in a micro-benchmark and
now costs about 8.5k, loop overhead included.
