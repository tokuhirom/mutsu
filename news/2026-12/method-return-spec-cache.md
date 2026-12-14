# A method's return type is resolved once per routine

ADR-21102 gave every capture-free sub a per-routine cache of its resolved
`--> T` spec, the type-check memo's key for it, and settled that methods take
the same cache. Methods never did: their compiled function is dropped after
registration, so `return_spec_capture_free` was always `false` for them, and
every method call with a return type re-resolved the spec, re-read the scope
to admit it to the memo, and re-probed whether it was a definite return.

The flag and the one-entry cache now live on the method body's
`CompiledCode`. A capture-free method resolves its spec once per registry
generation and owner class; its return check then takes the memo key and the
definiteness from the entry. A role method composed into two classes keys by
the owner, a type capture keeps the per-call path, and the debug build
cross-checks every hit against a fresh resolution.

The unit-lexical chain lookup (a free name read through a module's imported
lexicals) also walks package symbols instead of interning the candidate on
every call, and skips a candidate package it already probed.

Graph::Grid's a-star search (Grid-graph benchmark, 45x45 minus 30x30 grid)
went from 5.671G to 5.384G instructions, -5.1%.
