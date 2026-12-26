# `A, *.succ ... C` ends at the enum member C

With `enum E <A B C>`, the sequence `A, *.succ ... C` went past its endpoint and
repeated `C` for ever, and `1, 2 ... C` counted on without an end: a member was
not compared by its number. Both end now. `A, B ... D` steps by the numbers of
the members, `(A 1 2 3)`, as Rakudo does, and a member of an enum of strings ends
a sequence of strings. `True` as the endpoint accepts every item, so the
sequence has one.
