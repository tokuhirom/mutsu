# A routine literal with no custom trait skips the trait-handler probe

Building a closure from a routine literal (`sub ($x) { ... }`, a
`my &return = sub ...` in a loop body) asked `has_trait_mod_handler` whether
a `trait_mod:<is>` handler exists before it looked at the literal's traits.
That probe walks the proto, multi, function and imported-dispatcher tables,
and almost every literal carries no trait to hand it. Now the question is
asked only when a custom trait survives the filter.

On #7565's loop, which builds one `sub` literal per iteration (callgrind
slope over 200→1000 iterations, JIT and GC off, profiling build), the probe
cost 2,185 instructions per iteration without `use Test` and 1,326 with it.
Both are gone. Pinned by `t/oo/trait/anon-sub-trait-probe-deferred.t`.
