# A module's replay-unsafe value BEGIN runs at the parse too

A module's value-position `BEGIN` whose effect the precompilation entry
cannot record (`my @hex = BEGIN (^3)>>.fmt("%02x")`, a method call) still
waited for the module's prologue, and held every later `BEGIN` of the module
there with it. It now runs at the module's parse like the replay-safe ones and
keeps both forms in the expression's place (ADR-21056 A2): the replay for the
load that parsed, and the phaser as written for a load from the cached tree.

Keeping both forms moves ADR-18012 S1's record and replay one load later (the
load that parsed caches no bytecode); `t/tooling/precomp-begin-replay.t` now
reads its per-load counters one load later, as the maintainer approved on
#20166.
