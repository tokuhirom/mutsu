# `Trie.new` with native and typed-hash attributes takes the construction kernel

A class with a native `str`/`num`/`int` attribute or a `%` attribute with an
element type (`has Trie %.children`) never took the ADR-19399 construction
kernel: every `.new` ran the general constructor. ML::TriesWithFrequencies'
`Trie` has both. The kernel now stores a plain value of exactly the native
kind as it is (anything else still goes to the general path to coerce or
refuse), copies and checks a provided typed hash the way the general path
does, and seeds an unprovided one with its own empty hash. Copying a hash
into a typed `%` attribute also skips rebuilding it through pairs when the
source has no typed keys. Trie-creation with 3,000 words costs 3.341G instead
of 3.765G instructions (-11.2%, callgrind, profiling build); the trie it
builds is the same.
