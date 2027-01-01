# `self.A::m(...)` runs the wrapper of a wrapped multi

- A `multi method` of a class `A` that is wrapped (`A.^find_method("m").wrap(...)`) runs its wrapper when it is called as `$b.A::m(...)` on an object of a child class that has a `multi` of the name too. Before, the wrapper was left out, or its `callsame` ran the child's candidates.
- `.*m` and `.+m` no longer call the method of a role that the class overrides with another signature.
- `X::Multi::NoMatch` of a qualified call names the type of the object, not the named class.
- A `proto` in the class keeps the candidates of its parents out of `$obj.B::m(...)`.
