# Lexical import tables hash Symbols with Fx

The per-scope lexical import tables (`LexicalImportTables`: the imported sets, families, hook
values, unit sets and the operator/trait sets, plus the capture taken at `use` time) were keyed by
interned `Symbol`s but hashed with the standard library's SipHash. Every bare-name lookup in a
scope that imported a module (`lexical_import_binding`, the operator-binding probe,
`lexical_import_hook_term`, `bare_name_visible_here`) paid a SipHash round per probe.

A `Symbol` is a small interned integer, so the tables now use `FxHashMap` / `FxHashSet`, the
same hasher the other Symbol-keyed runtime tables use. On the Raku-Application-Benchmarks
euclidean-distance kernel (a call into a module routine in a hot loop) SipHash per call dropped
from about 38k to about 10k instructions, roughly 2% of the call's cost (#21074).
