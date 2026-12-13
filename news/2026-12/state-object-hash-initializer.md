# A `state` object hash keeps its initializer's key objects

`state %h{Any} = (Pair.new(Int, ...), Pair.new(Str, ...))` stringified every
key, so `%h{Str}` found nothing, while the same declaration with `my` worked.
The `state` initializer built the hash with the key-type-blind coercion, and a
later re-tag of the container cleared its key type again. It now builds the
hash the way a `my` store does (the entries record their key objects, and
tagging the container with its key type re-keys them by `.WHICH`) and keeps the
key type it read up front. Getopt::Long's `get-converter`, which looks
parameter types up in such a hash, works again: Getopt::Subcommands passes,
and Getopt::Long gets through 25 of its 45 tests before the separate #21649
(#21590).
