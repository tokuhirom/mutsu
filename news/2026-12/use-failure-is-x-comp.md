# An exception a `use` raises is a compile-time error (`X::Comp`)

A module whose `sub EXPORT` or mainline dies while a `use` loads or imports it
raised a plain `X::AdHoc`; rakudo raises `X::AdHoc+{X::Comp}`, since every `use`
runs while its unit compiles. `throws-like { EVAL 'use M <Nope>' }, X::Comp`
(Algorithm::Dijkstra's export test) now passes. The load also runs behind a
catch marker, so a `CATCH` around the `EVAL` no longer runs at the module's
throw site with the raw exception: it sees the compile error, as on rakudo
(#22484).
