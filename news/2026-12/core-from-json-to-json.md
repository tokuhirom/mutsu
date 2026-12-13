# The deprecated core `from-json` and `to-json` subs resolve with no `use`

Rakudo's setting still declares `from-json` and `to-json`, deprecated in
favour of JSON::Fast, JSON::Tiny or JSON::Pretty, as wrappers over
`Rakudo::Internals::JSON`. mutsu had the class but not the subs, so modules
that call `from-json` without importing a JSON module died with "Undeclared
routine" while loading: App::MoarVM::HeapAnalyzer and Module::Toolkit
(#21776).

Both subs are now builtins on the same codec as `Rakudo::Internals::JSON`,
compact unless given `:pretty`. Each call is recorded for the exit-time
deprecation report, as in rakudo. A `from-json` the program declares or a
module exports still wins.
