# A nullary routine that creates closures takes the zero-argument fast call

The zero-argument fast call refused any body that creates a closure, starts a
`gather` or calls a code value. A routine with no parameters and such a body,
`sub make() { my $v = 1; -> $x { $x + $v } }`, went through the full named
call path instead, where general resolution and binding cost about 8k
instructions per call on top of the body.

The light paths admitted these bodies in #17576 and ADR-20479: they open an
env root of their own and name the routine on it, so a closure captures up to
that root and its `return` targets the routine. The fast call now does the
same for a body whose inner code is closures (no inner routine declaration):
it always opens its scoped frame, names it with
`name_light_closure_frame`, links it to the program scope like the other
paths, and lets any targeted `return` that is not this routine's pass on.

Measured with callgrind on a release build (slope over 2,000 to 12,000 calls,
loop included):

| routine | before | after |
| --- | ---: | ---: |
| `sub m() { my $v = 1; -> $x { $x + $v } }` | 24,827 | 17,020 |
| `sub m() { my $v = 1; sub ($x) { $x + $v } }` | 25,168 | 17,264 |
