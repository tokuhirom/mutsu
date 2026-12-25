# A constant of a class body hides an outer one

`constant K = 'outer'; class C { constant K = 'inner'; say K; has $.x = K }` read the outer `K` in
the statements and the attribute defaults of the body, though not in its methods. They now read the
constant of the class or role (ADR-23781).

Two more names that meant the wrong declaration:

- `class A { my &get = { 5 }; say get() }` called the built-in `get`, not the variable of the body.
- `constant K = 'outer'; sub f(\K) { { K }() }` gave the constant's value: a sigilless parameter or
  variable now hides the constant in the closures nested in its scope too.
