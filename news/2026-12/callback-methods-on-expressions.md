# `.map`, `.grep` and `.first` start faster on expressions, Ranges and hashes

`self.items.map({ ... })`, `(^3).map({ ... })` and `|(^$n).map({ ... })` took
the general method dispatch on every call, although a call on a variable did
not. They now take the same short path: about 1 microsecond less a call, which
is a quarter to a third of the time for three elements. `@a.grep(...)`,
`@a.first(...)` and the three methods on a named hash skip the dispatch too.

The block of `@a.first({ ... })` runs without setting up a loop of its own when
it only reads the element, as the block of `.map` already does. Such a scan
leaves the elements it passes as they are instead of turning each into a
container.
