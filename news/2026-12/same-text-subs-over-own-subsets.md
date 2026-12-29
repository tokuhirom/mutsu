# Subs of one text in two routines keep their own subsets

Two routines that each declare `my subset S` and a `sub f(S $x) { $x }` shared
the first routine's `f`, so the second one checked its argument against the
wrong `S` (#25475). A nested sub whose text another routine repeats is now
registered as a declaration of its own.

`&f()` of such a sub, called while the other routine is still running, also
reads the variables of the routine it is written in.

A routine that declares a `my subset` also no longer leaves its other nested
subs and `multi` candidates registered after its call. They hid a sub of the
same name outside it, or joined the candidates of another routine. They stay
only when a closure of the routine, such as the subset's `where`, calls them.
