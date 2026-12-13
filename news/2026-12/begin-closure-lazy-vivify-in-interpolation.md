# A read inside `"{...}"` is a first touch of a lazily vivified variable

A scope variable that takes its static value at its first touch (ADR-21236)
now counts a read inside a string interpolation block as that touch. The
interpolation block reverted every write to an internal name on exit, the
variable's "touched" flag included, so a later read still took a value a
`BEGIN`-time closure wrote afterwards:
`my $u; BEGIN { $h = { $u = 3 } }; say "{$u // 'none'}"; $h(); say $u` now
prints `none` then `(Any)`, as rakudo does, instead of `none` then `3`.
