# `$t := <value>` binds without the general store

A statement that binds a scalar variable to a value (`$t := 5`,
`$t := nqp::atpos($list, $i)`, `$t := Foo.new`) now compiles to one
`BindLocalValue` op. When nothing but the slot names the variable, the op does
what the general bind store would: it records the name as immutable, puts the
value in a readonly binding cell in the slot, and mirrors that cell into the
frame's environment. Anything else (a container, a type object, an aggregate, a
`Pair`, a variable a closure shares) still runs the general store. A repeated
bind of the same variable refills the slot's own cell in place while only the
slot and the env mirror hold it, and a bind to a constant or a local folds its
two bind marks into the op. A `$t := 5` loop iteration went from about 6,100 to
1,140 instructions (callgrind, release build, loop kernels off).
`MUTSU_BIND_LOCAL_SLOT=off` turns it off with the scalar rebind.

This is stage K0 of ADR-9291. The closure-capture analysis also now counts the
fused `:=` ops as stores of their target, as it counted the `SetLocal` they
replace.
