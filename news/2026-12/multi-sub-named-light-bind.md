# Multi subs with named parameters bind light

A cached multi sub winner whose named parameters have fast types and
constant defaults now binds through the same named light bind an `only`
sub uses, instead of the general binder. A call such as
`d($k, $x, :$m = 1)` dispatched to a multi candidate drops from about
28.4k to 14.2k instructions (#22600). Calls that pass an Array or Hash by
name keep the general binder, which shares the caller's container.
