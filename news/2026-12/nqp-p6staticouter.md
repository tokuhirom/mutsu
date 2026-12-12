# `nqp::p6staticouter` walks a static-code descriptor chain

`nqp::p6staticouter($do)` now answers the code a code object was declared in:
a fresh code object named as the enclosing routine, or `<unit>` at the top,
whose own static outer continues the chain until `nqp::null` (#11505,
ADR-11505 §2.6).

ADR-11504 §2.3 had planned a weak link from each compiled chunk to its parent
chunk. Mapping the compiler showed it could not hold: a program's or module's
mainline chunk is never in an `Arc`, compiler post-passes deep-clone parent
chunks with `Arc::make_mut` after their children exist, and named routines live
in flat tables decoded lazily as separate copies. ADR-21159 replaced it: every
`CompiledCode` carries an `Arc<StaticCodeInfo>` with the code's name, an
identity and the descriptor of the code it was declared in. The links point
only from child to parent, so there is no cycle; a cloned chunk shares its
descriptor; and the precompilation codec stores the chain, so a module restored
from the cache answers the same chain as a fresh compile
(`t/modules/compunit/p6staticouter-precomp-warm-cache.t`).

The chain ends at the program's `<unit>`, where rakudo continues into its
setting's units, and a bare block mutsu compiles inline does not appear in it
(`docs/rakudo-divergences.md` D7). A method's `$!do` is not reachable through
`nqp::getattr` yet (#21190).
