# A multi method with `where` candidates replays its `where` walk

A call to a multi method whose candidates differ by `where` clauses (or
literal parameters) ranked every candidate again on every call: the
type-keyed winner cache cannot hold a value-dependent winner, so Raku++'s
`multiwhere` benchmark kernel (400k calls of a two-candidate multi, one with
`where * > 0`) spent ~58k instructions a call, 8x rakudo.

Everything in that resolution except the `where` outcomes is a function of
the receiver class, the method and the argument types. The resolver now
records, per such key, the `where` checks it ran, their outcomes and the
winner they led to. A later call of the same key replays it: it runs exactly
the `where` clauses a fresh resolution would run, in the same order, and
returns the recorded winner; an outcome not seen before falls back to the
full resolution, which is handed the outcomes already decided so that no
`where` clause runs twice. Ambiguous or failing resolutions are not recorded.

`multiwhere` drops from 3.86 s to 1.44 s and `multiwhere-steady` from 26.6 s
to 10.8 s locally (rakudo: 0.45 s and 1.3 s). The rest of the gap is the
`where` check's generic argument match and the general binder the winner is
called through (#22467 stays open for it).
