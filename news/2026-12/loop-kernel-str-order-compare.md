# Loop kernels compare `Str` lanes with `lt`, `gt`, `le` and `ge`

ADR-22513's `Str` value lanes gave loop kernels `eq` and `ne`. A loop that
also ordered two `Str` variables still declined its kernel:
`$c-- if $a lt $b` compiles to the fused `StrCmpLocals` op, and the typing
pass admitted that op only for `eq` and `ne`. Raku++'s `streq` kernel has
exactly this loop, so it ran in the interpreter.

All six comparisons now go through the same leaf helper. It orders the two
strings the way the built-in operators order two plain `Str`s
(`str_prim::str_order`). The kernel entry declines when any of the six
operators has a user candidate, or when a user `^find_method` could answer
instead.
