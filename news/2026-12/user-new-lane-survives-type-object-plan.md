# `method new(*%_)` keeps its constructor lane again

A class whose `new` forwards a named slurpy into `bless`
(`method new(*%_) { self.bless(|%_, ...) }`) has its own replay, the
user-new lane. Since type-object calls started sharing the plain-method lane
and its plan, that lane was never installed: the first call's plain-lane gate
refreshed the method caches for the new registry generation, and the refresh
cleared the constructor nomination the dispatch tail needs. The plan then
answered every later call, so the faster lane stayed shadowed.

The opcode now settles the generation before it nominates the call, so the
first call installs the lane and every warm call takes it.
`benchmarks/bench-ctor.raku` gets back the instructions and allocations it
lost.
