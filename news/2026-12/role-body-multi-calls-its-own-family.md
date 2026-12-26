# A `multi` in the body of a role in a block can call itself

The routines of a role's body run in the scope of the composition that calls
them. A routine called from there by a sibling, by itself or from a nested sub
ran in the package of the code around the role instead, and did not find its
own family:

```raku
{
    my role O {
        my role W { }
        multi sub rr(W $e, $o)   { "c" ~ rr($e, Str) }
        multi sub rr(W $, Str $) { "s" }
        method go { rr(Any but W, Version) }
    }
    my class C does O { }
    say C.go;    # cs; it died with "Unknown function: rr"
}
```

A class declared in the role's body is also accepted there as the type of a
parameter or a variable that takes a mixed-in instance (#24437).
