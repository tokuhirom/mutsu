# A module's own compile hosts declarator slangs in process too

Declarator slangs moved into the program's own interpreter for the program's
parse (ADR-19903). A module whose own compile used one still ran it on the
activation interpreter and replayed its actions. That was kept because such a
module might be precompiled, and a precompiled form cannot carry the objects
the action minted.

A module that uses a slang is not precompiled today. A class body that adopts a
parse-time meta-object now also marks its compile uncacheable, so no future
cache can serve a stale copy. The module's own compile therefore hosts the
slang in process as well. The activation interpreter is left with only the
slangs the compile-time loader does not take (ADR-17558 §7.10).
