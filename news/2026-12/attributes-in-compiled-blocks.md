# `.map({ $_ + $!k })` and `.map(*.chars)` in a method run compiled

A `.map`, `.grep`, `.first`, `.max` or `.min` block that reads a private
attribute (`$!k`, `@!l[$i]`, `%!h{$_}`) of the method's object now runs in the
method's compiled body, as a block that reads the method's own variables does.
So does a `.join` without a separator after such a call, and a block that calls
a built-in method or function on its item (`*.chars`, `{ .abs }`,
`{ sqrt($_) }`) or a generated accessor.
