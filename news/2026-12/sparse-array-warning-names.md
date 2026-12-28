# Warnings identify missing array elements

With `my @a; @a[1] = 1`, the warning from `@a.map(* + 1)` now names
`@a[0]`. An explicitly stored `Any` still reports `@a`. The same distinction
applies to topic loops, `grep`, `first` and numeric reductions. Reading a
missing slot leaves it absent (#23183).

In a hyper operation such as `@a[1,0] >>+>> 1`, warnings also use the
original subscript when the compiler can identify the selected elements.
