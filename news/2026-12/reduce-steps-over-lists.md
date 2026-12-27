# Faster `reduce` steps that take a list apart

A `reduce` block that returns a new list made of the old one's elements, as
RIPEMD-160's rounds do, now runs a compiled body from start to end:
`$A[4]` handed on, `|$A[1..3]` as a call's arguments, the value of a `BEGIN`
and `mod` no longer send it back to the interpreter.

A slice such as `|@a[0..1]` of an array that another thread is growing no
longer dies with an internal error.
