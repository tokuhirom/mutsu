# `.wrap` works on a package's `our proto`

`&M::f.wrap(...)` on an `our proto sub f` of a module or class died with "Code object has no compiled body" at the next `M::f(1)`. The wrapper now runs, and `callsame` reaches the candidates, for a qualified call, a call through `&M::f` and a short-name call inside the package (#23187). `&M::f` holds the family's candidates, as `&f` does.
