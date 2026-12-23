# Every write to an element without a container is refused

An array or hash element can hold a bare value instead of a `Scalar`: `*@x`
filled from bare arguments, `BIND-POS`, `BIND-KEY`. A plain `@x[0] = 1` was
refused, but several other writes went through, were dropped silently, or
replaced the element (#23158). These now die as in rakudo:

- `@x[0] += 1`, `x=`, `min=`, `.=`, `»+=»`, `».=` and a list assignment that
  names the element: `X::Assignment::RO`, "Cannot modify an immutable Int (3)";
- `@x[0][0] = 1` on an element that is not a container, which used to put a
  new Array in its place: `X::Assignment::RO`;
- `@x»++`, and `$_++` in `.map` or `.grep`: `X::Multi::NoMatch`;
- an `is rw` parameter of a `.map`, `.grep` or `.first` block:
  `X::Parameter::RW`.

An `Array` held bare is still written through (`@x[0][0] = 1`), and elements
with containers behave as before.
