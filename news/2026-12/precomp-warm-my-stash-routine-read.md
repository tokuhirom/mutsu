# A warm module load reads its routines through `MY::` in the right order

A module whose mainline reads its own routines through the `MY::` stash
(`my %pad = MY::.grep({ .key.starts-with('&') })`) stopped a debug build with
"a `&self` candidate probe of "alpha" while its registration is deferred" on
its second, cache-hit load. A warm load defers registering a module's routines
until a lookup names them (ADR-21203), and the stash read looked the routine up
without that step; the release build answered right only by chance.

The `MY::` routine read now materializes the name's deferred registration first,
as a `&name` read does (#22191).
