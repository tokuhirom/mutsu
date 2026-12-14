# callsame and friends no longer deep-copy the method declaration per call

A deferral frame (`callsame`, `nextsame`, `callwith`, `nextwith`,
`nextcallee`, and the frame a wrapped method's chain pushes) held each
candidate method as its own boxed copy of the declaration. Taking the next
candidate cloned that copy, so every deferral paid two deep copies of a
`MethodDef` and their drops, and the copy started with a cold frame plan
that was rebuilt on every call. The frame now holds the declaration as a
shared reference (ADR-12875 D2). A wrapped method's entry hands on the
resolver's own shared declaration, so its memoized frame plan stays warm.

Per call (callgrind, release): a `callsame` into the parent class's method
34.7k to 32.5k instructions (-6%); a wrapped method's call another ~6k
fewer on top of #22059 (65.0k before both, 55.1k after).
