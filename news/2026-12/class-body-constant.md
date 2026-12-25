# A constant of a class body hides an outer one

`constant K = 'outer'; class C { constant K = 'inner'; say K; has $.x = K }` read the outer `K` in
the statements and the attribute defaults of the body, though not in its methods. They now read the
constant of the class or role (ADR-23781).
