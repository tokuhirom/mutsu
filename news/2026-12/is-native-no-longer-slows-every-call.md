# Declaring an `is native` routine no longer slows down every other call

NativeCall gives each `is native` routine its native body through a `$!do`
rebind. mutsu stores that body as the innermost entry of the routine's wrap
chain, and storing it also set the process-wide "some routine is wrapped"
flag. From then on, every fast path that asks the flag stepped aside for
every call in the program: the call kernels, the method and loop kernels,
the JIT site arm, the built-in routine call lane and the owed-argument
binder. On top of that, each by-name call looked up its routine again to see
whether it had a chain.

A `$!do` rebind now sets only the per-routine flag and a second, narrower
global one. The fast paths that cannot reach a `$!do`-bound callee check a
flag that only a real `.wrap` sets. Those are the paths that run a callee from
the name-keyed caches (which never hold a routine with a chain) and the paths
for built-in routines no user code declares. The by-name check answers from
the set of `$!do`-bound names instead of resolving the routine. A `.wrap` made
later still turns every fast path off, as before.

A loop that calls `sub f($x, $y) { $y }` went from 8,177 to 69 instructions
per iteration when the program also declares one `is native` routine: the
loop kernel takes it again, as it does without the declaration. Anton's
Find-clusters and Quantile-regression benchmarks (#21074, #22598) load native
routines and make many sub calls.
