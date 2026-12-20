# Specialized method bodies assign whole hash attributes

A specialized method body (ADR-22739) now runs `%!h = %p`, the whole
assignment of a Hash to a hash attribute, as ML::TriesWithFrequencies'
`setChildren` does: the attribute's own container is refilled in place, so
anything holding it sees the new entries, and each value is checked against
the attribute's element type first. A `%` parameter that receives a Hash
binds in the specialized body too. Trie's `setChildren` no longer runs on a
method frame.
A value bound into the source with `:=` is copied as a snapshot, as the
frame does. Trie-creation with 3000 words drops from 4.684G to 4.416G
instructions (-5.7%); the trie-merge fixture drops 6.9%.
