# A closure may hand a bound variable to a parameter that writes it

`my $n := @a[0]; r("x", { f($n) })` died with "Cannot modify an immutable Int"
when `f` writes its parameter (`\h`, `is rw`) and `r`, which calls the closure,
has a read-only parameter that is also named `$n`. The closure now finds the
variable as writable, or as read-only, as it was where the closure was made
(#25885). The same holds for the `is rw` and `<->` parameters of a loop, `state`
variables and `is copy` parameters.

Two silent errors are gone as well. The body of a proto that writes its
parameter (`proto f(\h) { h = 5; {*} }`) also wrote the parameter of the calling
routine, and a closure that calls a method named at run time (`F."$name"($n)`)
wrote a copy of the variable.

A closure that calls a `multi`, or a sub declared in a block, through a code
value (`&f($n)`) hands it the variable too, not a copy.
