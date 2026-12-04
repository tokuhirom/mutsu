# A module's proto of a built-in operator imports at parse time

A program's top-level `use` imports at parse time (ADR-17558 §7.19). The one
exception was a `use` whose module exports a `proto` of a built-in operator,
such as `proto sub infix:<div>`. That `use` still imported at run time,
because the registry path a parse-time import takes lost the proto. Without
the proto, the family stopped shadowing the core operator, and
`BEGIN say 42 div 9` raised `X::Multi::Ambiguous` against the core candidate
(#20131).

Two things lost it:

- A bare-file module registers its `proto` under `GLOBAL::name`. The
  registry path did not count that as a real proto.
- The import read the protos to install only after it had shadowed the
  target family. The bare file's own proto has the same `GLOBAL::name` key,
  so the shadowing had already removed it.

The import now recognizes the bare file's own proto and reads its protos
before shadowing. The exception is gone. A `BEGIN` after the `use` and the
unit's own code both dispatch to the proto's candidates only, as on rakudo.
