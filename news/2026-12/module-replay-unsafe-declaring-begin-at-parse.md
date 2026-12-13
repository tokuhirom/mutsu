# A module's replay-unsafe `BEGIN my $x = EXPR` runs at its parse

ADR-21056 amendment A2 lets a module `BEGIN` whose effects the precompilation
entry cannot record (a method call, a stash binding) run at the module's parse,
keeping the `BEGIN` as written beside the replay of that run. A declaring
`BEGIN my %h = EXPR` was still declined: it waited for the prologue, and held
every later `BEGIN` and `use` of the module in the prologue behind it, on every
load. OpenSSL's `BEGIN my %libraries = Rakudo::Internals::JSON.from-json: …`
is this shape.

It now keeps both forms too: the declaration as written, which a load from the
cached tree runs again in the prologue, and the declaration holding what the
parse-time run left, which the load that parsed compiles. A later `BEGIN` runs
once, at the compile. This covers a `unit` package body and the unit's top
level, including `BEGIN my ($a, @b) = EXPR` at the top level; a signature
declaration in a nested scope, a value-position `BEGIN` and a `will begin` are
still declined.
