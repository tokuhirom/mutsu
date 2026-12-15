# An installed distribution's META keeps its lists

`CompUnit::Repository::Installation.install` writes the distribution's META
to `dist/<id>.json`. zef hands it a `Zef::Distribution::Local`, whose META
lists (`depends`, `resources`, ...) sit in item containers, and the writer did
not look through a container: each such list was written as its `.Str`, so
`"resources": ["libraries/DistanceFunctions"]` became
`"resources": "libraries/DistanceFunctions"` and a two-entry `depends` became
one space-joined string.

The resource file itself was copied, but `%?RESOURCES` of the installed
module is built from that `resources` list, so it no longer knew
`libraries/DistanceFunctions`. Every `is native(%?RESOURCES<libraries/...>)`
sub then looked its symbol up in the process itself and failed. In
Raku-Application-Benchmarks' Find-clusters run (#21074),
`Math::DistanceFunctions` caught that failure on every distance, printed
"Could not use native implementation." and computed the distance in Raku
instead; `ML::TriesWithFrequencies::Native` and `Math::SparseMatrix::Native`
lost their libraries the same way.

The writer now looks through containers and mixins, and escapes strings as
JSON rather than with Rust's `Debug` format. Distributions installed by an
earlier mutsu keep the broken META until they are reinstalled.
