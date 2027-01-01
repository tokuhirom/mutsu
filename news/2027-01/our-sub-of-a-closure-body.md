# `our sub` in a closure, a thread or a `BEGIN`, and nested subs in a class

An `our sub` keeps the variables and routines beside it also where a closure,
the block of a `.map`, a `start` block, a thread or a `BEGIN` declares it
(#25850).

And in a class with a `my $x`, a sub inside a routine that has an `$x` of its
own could read the class's: `method m($x) { my sub h { { $x }() }; h() }`, or a
sub declared in a closure, from the third call on.
