# Specialized method bodies read class-scoped accessors

A specialized method body (ADR-22739) now reads a class-scoped `my $.x`
accessor such as ML::TriesWithFrequencies' `self.trieRootLabel` without
handing the call back to the frame, and builds an object from a single
`key => value` named argument. Trie's `make` now runs to its end in the
specialized body.
