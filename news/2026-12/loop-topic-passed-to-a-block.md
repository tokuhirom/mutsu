# `f($_) for @l` with `my &f = { $_ = 7 }` stores into `@l` again

Since #25750 the loop keeps its `$_` in a local slot alone, and a block called
with it wrote to a copy.
