# `Point.new(x => $_)` stops boxing the topic per argument

A named argument naming a caller variable, `key => $var`, has to hand a
callee that writes through (an `is raw` parameter, a `*%h` slurpy, a `|c`
capture) the variable's container. Since #19384 a `CallMethodMut` site
carries such an argument lazily and decides once it knows the callee: the
default constructor, which only copies the value into an attribute, takes the
variable's current value, and every other callee gets the shared cell.

That covered variables with a local slot only. The topic `$_` of a block
loop (`for ^N { Point.new(x => $_, ...) }`) has no slot in the enclosing
routine, so it kept the eager path: every call promoted the env entry to a
shared cell by name, ~1.3k instructions per argument.

A slotless topic is now lazy too: the site reads it by name exactly as its
`GetGlobal` read it (`topic_read_shortcut`), hands a bare List/Array/Hash or
Seq topic on unboxed as the eager capture does (#12518), and falls back to
the cell whenever only the full read can answer, or the callee is not the
default constructor.

`benchmarks/method-call.raku`, callgrind, `BENCH_DET=1`: 227,903,546 →
214,646,338 instructions (-5.8%; -6.9% against `main` before #19521).

Writing the found bug down too: a named argument does not see a write to its
variable made by a later argument of the same call for a sub call or a
`given` topic (#19522), on `main` as well; the new test marks the topic case
`todo`.
