### A nested element that does not exist can be passed to a method that writes it

`$obj.m(%h<a><b>)` died with "expects a writable container" when `%h<a>` did
not exist and `m` declares its parameter `is rw`, `is raw` or sigilless. The
same argument of a sub already worked: the parameter's first write creates the
levels on the way. It now does so for every kind of method call: a multi, a
private method, `$obj."$name"(...)`, `$obj.?m(...)`, an object with a `CALL-ME`,
a `|c` capture, and an argument after a `|slip`. A parameter that is only read
still creates nothing.

Two neighbours are fixed as well. A named argument (`f(x => %h<a>)`) of a
missing element binds an `is rw` parameter, and a scalar attribute that holds
nothing yet can be the root of the path (`self.m($!s<a>)`,
`my $x := $!s<a><b>`).
