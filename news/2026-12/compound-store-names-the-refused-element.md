# `@a[0, 1] += 1` writes the slice, and a refused `OP=` names the element

A compound assignment to a slice (`@a[0, 1] ~= "x"`, `%h<a b> ~= 1`) keeps its
subscript in a temporary so that it is evaluated once. The temporary turned the
list into a single index, so the result landed in the wrong element. The slice
is now written as a slice.

Modifying an element that has no container reports what rakudo reports:
`(1, 2)[0] += 1` and `.= succ` say `Cannot modify an immutable Int (1)`, `++`
and `--` say no candidate takes the value, and `=` still names the List.
`%h<a>[0] = 1` on a List inside a Hash is refused now; it used to change the List.
