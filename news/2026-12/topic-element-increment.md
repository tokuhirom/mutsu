# `++` and `--` on an element of the topic are no longer lost

`given %h { .<a>++ }`, `with %h { .<a>-- }` and `.<a>++ for (%h,)` step the element; the block had read `$_` from a place the step did not look in, so the write was silently dropped.
