# More sub calls skip the ordinary dispatch

The short way into a sub that the last calls of its name have proved plain
(ADR-23021) now also serves a sub that `MAIN` or a callback calls, and a sub
that runs through the light bind or the specializing tier. A call from
`MAIN` takes about 540 instructions less; one of a sub like
`sub f(Str $c) { $c eq 'a' }` about 350 less (#17971).
