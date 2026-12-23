# A write to an element of the topic is no longer lost

`given %h { .<a>++ }`, `given %h { .<x><y> = 1 }`, `with %h { .<a>-- }` and `.<a>++ for (%h,)` write the element; the block had read `$_` from a place the write did not look in, so the write was silently dropped.
