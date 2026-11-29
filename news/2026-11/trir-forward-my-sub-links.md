# A forward call to a `my sub` of the same block links once

A TRIR routine is compiled where it is declared. Its call to a routine declared later in the
same block is therefore a `CallGen`, which links at run time against the by-name resolution
state. Until now, every call recomputed that state (`fn_resolve_gen`, the current package and
the running frame's lexical package) and probed a per-interpreter map.

JSON::Fast's decoder pays for this about 91,000 times per decode run, because its `my sub`s
are mutually recursive (`parse-obj` → `parse-thing` → `parse-obj`). Whatever the declaration
order, one direction is a forward reference.

ADR-19656 (Proposed) removes the recompute when the compiler can prove which routine the name
denotes. When a scope closes, it checks each pending `CallGen` site. If the scope declares the
site's name as exactly one plain `my sub` with a TRIR chunk, the site records that routine's
fingerprint. If the scope does not declare the name, the lookup continues in the enclosing
scope.

At run time, the site's first call reaches the routine through the ordinary dispatch and keeps
a weak link to its chunk. Every later call binds and runs that chunk through the `CallGen`
binder directly.

`bench-json-fast-decode@net+jit` (`BENCH_DET=1`) went from 807.5M to 777.2M instructions
(-3.75%).
