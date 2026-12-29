# `my ($a, $b) = @x` and array slices run in compiled bodies

A hot method or sub left its compiled body at `my ($a, $b) = @x` when `@x` was
an array rather than a list, and at every slice. Both now run inside it: a slice
`@x[0, 1]`, `@x[1 .. 3]` or `@x[1 .. *]` does when what follows only reads it,
as `my @y = ...`, `my ($a, $b) = ...`, `[+]`, `.sum`, `.elems`, `.max`, `.min`
and `.join` do. A slice that is kept still holds the containers of the elements.
