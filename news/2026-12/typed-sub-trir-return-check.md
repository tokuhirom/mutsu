# A TRIR routine checks a user-type return type through its own cache

TRIR, the typed register tier that runs small routines without the bytecode
frame, declined any routine whose return type the light tag check could not
classify (`sub f($x --> Foo)`). Once such routines took the light call paths,
that tier was the remaining gap: the same sub without a return type ran as
TRIR at 4.3k instructions per call, the typed one on the light path at 10.4k.

A return type now reaches TRIR when its resolution needs no env: it names no
type capture, sigilless binding or constant (ADR-21102 §2.1) and no lexical
type (`my class`, whose storage name only the declaring scope's env maps).
The chunk carries a one-entry return-spec cache keyed by registry generation
and the routine's declaring package. On the way out it resolves the spec
through that cache, FETCHes a returned `Proxy` once, and runs the memoized
check, as the full call path finishes a natural completion. A definite spec
and a lexical type keep the light path.

`sub f($x --> Foo) { $x }` went from 10.4k to 5.8k instructions per call
(release, callgrind), 1.34x the untyped sub, which closes #22234.
