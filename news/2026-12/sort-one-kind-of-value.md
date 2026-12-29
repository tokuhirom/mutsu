# `sort` on plain numbers and strings compares less

Sorting a list of nothing but `Int`s, or of nothing but `Str`s, checks the kind
of its elements once instead of at every comparison. The same holds for
`sort(*.chars)` and other key functions whose keys are all `Int`s.

`@b = @a.sort` and `@b = @a.reverse` also copy the values directly when `@b` is
a variable of an enclosing scope or an attribute. Before, only a `@b` of the
same block did, and the others first put every element of `@a` in a container.
Assigning one array of plain values to another is about 20% faster.
