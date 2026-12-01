# A raw parameter binds an Array of cells as itself, not as a slice copy

Binding a value to a sigilless (`\x`) parameter asked whether it was a slice
lvalue (`f(@a[0, 1])`, `f(@m[*; 0])`), whose whole-value assignment
distributes over the selected elements. The test accepted any Array whose
elements were all container cells. An ordinary Array becomes one as soon as a
`for` loop has bound its rw topic to every element, so after that each such
bind re-homed the Array in a flagged copy: a `push` through the parameter went
to the copy and was lost, and the copy was no plain container any type-check
memo could key.

JSON::Fast's `to-json` hit the second effect on every array it wrote after the
first encode: `pretty-positional`'s `for` loop turned the array's elements
into cells, and from then on each of `jsonify`'s ~14 `nqp::istype` checks on
that array took the full type check (~19k instructions each) instead of the
memo.

Now only the flag says what a slice is. Every slice producer already set it;
the two that did not (a 6.e one-leaf associative slice, and a hash slice read
for a terminal bind such as `f(%d<a>{'x', 'y'})`) set it now, and a slice
argument through a scalar (`f($h{'x', 'y'})`) selects from the held hash.

`bench-json-fast-encode` (profiling build, JIT on, `BENCH_DET=1`, warm, whole
process): 377,108,423 → 313,928,287 Ir (−16.8%).
