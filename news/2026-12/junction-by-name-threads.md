# A junction variable passed by name threads the call

`f(1, x => $j)` with a junction in `$j` ran the body once with the whole
junction when `:$x` is an `Any` parameter; it now runs once per eigenstate, also
when the call site is cached.
The same holds for a method, and a `multi` no longer fails to resolve.
