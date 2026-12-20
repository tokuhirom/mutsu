# Multi winners remember whether they can take the light call plan

Every call that dispatched through a multi (or a proto) asked again whether
the winning candidate could be bound by the light named-call plan, walking
its parameters each time (about 2.4k instructions per call). The verdict
depends only on the routine's compiled shape, so it is now computed once and
kept on the routine; a clone (a wrapped or adapted routine) starts empty and
answers from its own shape. A small named-argument multi call drops from
3.25 to 2.77 µs, and one behind a signatured proto from 4.46 to 3.76 µs.
