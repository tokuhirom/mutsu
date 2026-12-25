# `&!code(@a[0])` writes the element when the attribute's code binds it `is rw`

Code held in a private attribute and called through it (`has &!g`, `&!g(@a[0])`)
now receives the element, hash value or accessor container its signature asks
for, as `$code(@a[0])` already did. Before, an `is rw` parameter died with
"expects a writable container", and a bare block's `$_ = ...` was lost.

The question was asked by name, through every tier of the code-variable lookup,
and never found the attribute. Reading the attribute directly also makes these
calls cheaper: a `&!gen($n, $_, self.dimension, $!points)` call spent about a
third of its instructions there.
