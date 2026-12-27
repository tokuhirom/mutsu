# Methods with nested `for` loops run compiled

A method or sub whose `for` loop holds another `for` was left to the bytecode
interpreter: the specializing tier took one `for` at a time. It now compiles
them at any depth, and several loops that name their variable alike.
The same methods often fill an array or a hash of their own, so
`@x.push(...)`, `@x[$i] = ...`, `%h{$k} += ...`, `my @x = 0 xx $n` and
`for %h.keys.sort` on such variables run there too.

A method is also compiled after a few calls, not a few hundred, once one of
its loops has proved hot. Together these speed up the product of two sparse
matrices in Math::SparseMatrix.
