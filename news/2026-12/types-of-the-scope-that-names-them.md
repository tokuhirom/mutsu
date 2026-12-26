# A type name means the type of the scope it is written in

A sub, method or class that is used from a block with its own `my class A` no
longer takes the block's `A` for the one it was written with (#24597):

```raku
my class A { method v { 1 } }
sub f { my class K is A { has A $.a .= new; method z { A.v } }; K }
{ my class A { method v { 2 } }; say f().z }    # 1, was 2
```

This covers parents, roles, the types and defaults of attributes, defaults of
parameters, the bodies of methods, and the blocks of `.map`, `.grep` and
`.first`.
