# A frame-lexical TRIR routine resolves its free variables once per activation

JSON::Fast's `to-json` helpers are frame-lexical routines (ADR-0113): `my sub`s
that only their declaring routine and each other call by bare name. Their free
variables (`@out`, `$comma`, `$pretty`, ...) are the declaring activation's,
found by walking the env for the hidden alias each declaration bound. That
walk ran on every TRIR entry: 86 times per `to-json` of the benchmark document,
once per hash or array value, for the same activation and the same answers.

A frame-lexical TRIR frame now carries its declaring activation's id
(`TrFrame::activation`). A sibling it calls by bare name, linked directly or
through the frame-lexical door, runs in the same activation, so it inherits
the id. A frame entered from bytecode opens a new id. The bindings are
memoized per activation and binding generation. Only bindings that are the
activation's own are memoized: cells, and values its aliases hold. The memo is
dropped when the frame that opened the activation returns. Nothing can rebind
those aliases while the activation is suspended in the call. A second
activation of the same routine, started from inside the first, gets an id of
its own (`t/vm/scope/adr20992-trir-frame-lexical-activation.t`).

Also, a method call or generic call out of a TRIR body no longer allocates a
`String` for the callee's name.

Callgrind, release build, `bench-json-fast-encode` slope over N=20..80:
2.888M to 2.699M instructions per encode (-6.5%). Binding resolutions per
encode: 86 to 3.
