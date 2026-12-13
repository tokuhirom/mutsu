# `.HOW.archetypes` hands back one shared instance per kind

Every `.HOW.archetypes` call built a fresh `Metamodel::Archetypes`: an
attribute map and six interned names. AttrX::Mooish asks for it per attribute
per object (#15688). Rakudo's metaobjects return one shared instance per kind,
which `nqp::eqaddr` shows. mutsu now does the same: one instance per
combination of flags, built on first use.

On a loop of `$how.archetypes(Foo).nominal` plus `Int.HOW.archetypes.nominalizable`
(callgrind slope over 200→1000 iterations, JIT and GC off, profiling build),
an iteration went from 118,951 to 105,948 instructions, about 6.5k per call.
Most of what remains is method dispatch. Pinned by
`t/oo/mop/how-archetypes-shared-instance.t`.
