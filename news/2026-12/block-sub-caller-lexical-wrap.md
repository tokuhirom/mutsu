# A wrap through `CALLER::LEXICAL::<&name>` reaches a block-scoped sub

A block-scoped `sub` keeps a copy in its scope's env for the code that outlives
the block, and `CALLER::LEXICAL::` answers `&name` from that copy. The copy was
minted with a fresh `RoutineCell`, and since a wrap chain lives on the routine's
cell (ADR-20889 W1), `CALLER::LEXICAL::{'&a'}.wrap(...)` wrapped a routine nobody
calls. Memoize's by-name `memoize('a')` therefore memoized nothing. The copy now
shares the registration's cell (#21436).
