# `with` tests definedness without a method dispatch

`with X { ... }` and `without` evaluate `X` once and ask whether it is
defined. That question was a generic `.defined` method call. It now uses
`CallDefined`, the same definedness test `andthen` and `orelse` make: a user
`.defined` (on a class, a type object or a role mixin) is still dispatched,
and any other value answers structurally. This saves about 0.9k instructions
per `with`. JSON::Fast's `jsonify` runs one per value it writes, so
`bench-json-fast-encode` drops 1.1% (645.96M to 638.78M instructions under
callgrind).
