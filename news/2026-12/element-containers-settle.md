# Loops that hand out element containers no longer slow down what follows

`for %h.kv -> $k, $v`, `%h.values`, `for @a { $_++ }`, `@a.kv` and similar
code gives out the containers of a hash's or an array's elements. The elements
then stayed in those containers for good, and the fast paths for element reads
and stores declined them for the rest of the program: after one
`for %h.kv -> $k, $v {}`, `%h<a> = 3` took about 25 times as long.

- Hash element reads, stores, `++` and `--` now work on elements in plain
  containers directly.
- When a loop starts, array elements whose containers nothing else holds any
  more are taken out of them.

A variable bound to an element, a kept `Pair` or a kept `Seq` still sees every
store made to the element, and the other way round.
