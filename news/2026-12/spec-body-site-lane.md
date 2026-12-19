## Faster calls to specialized leaf methods and cheaper sunk objects

A method whose body the specializing tier compiled (ADR-22739) is now run
straight from the call site's inline cache and from JIT site arms, like a
method kernel, instead of going through the full call-plan replay. A sunk
plain object (such as the `self` a fluent setter returns) no longer walks the
whole sink path when its class has no `sink` of its own.

`$o.setKey("a")` with `method setKey($k) { $!key = $k; self }`, in a loop:
4.4k -> 3.2k instructions per iteration.
