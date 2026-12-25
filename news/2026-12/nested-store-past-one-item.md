# Nested stores past a value that is one item

A positional subscript on a value that is no list, such as `$n[0]`, stands for
the value itself. Chained stores such as `$n[0][0] = 5` and `@a[0][0] = 5` now
follow that rule and write the variable or the element, and a chain may close
with `*`. `++` and `--` on a slice (`@a[*]++`) raise X::Multi::NoMatch
(#24163).
