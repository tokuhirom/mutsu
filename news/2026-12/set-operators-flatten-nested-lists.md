# Set operators flatten a nested list beside a Bag or a Mix

`((1, (2, 3)) (+) bag(9)).elems` is now 4: a list operand of a set operator is
flattened whatever the other operand is. It used to be flattened only when no
Bag or Mix took part. Only `(+)` between two lists still counts the elements as
they are, as in rakudo.

A reduction with a set operator over a single Bag or Mix answers that value, so
`[(+)]` over an instance of a class that inherits from `Mix` keeps its class.

`(<+)`, `≼`, `(>+)` and `≽` exist in 6.c only. From 6.d on they fail with the
message rakudo gives, "(<+) was removed in v6.d, please use (<=) operator
instead".
