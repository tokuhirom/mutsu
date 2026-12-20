# Specialized method bodies build objects from a list

The specializing tier (ADR-22739) now compiles the `make` method of
ML::TriesWithFrequencies, which builds a chain of nodes from a word:
`@chars[*-1]`, a loop over `@chars[^(*-1)].reverse`, `Type.new` with
`key => expr` next to `:$value` and `:%children`, `my %h = k => $v`, a typed
`my` reassigned in the loop, and `.push` of a Pair. A run that stops after its
first effect hands its work to the frame and no longer counts toward giving
the body up. The Trie fixture runs 16% fewer instructions, and
Trie-creation over 3000 words 11% fewer.
