# A `$!do`-rebound routine keeps its call target across calls

Upstream NativeCall's backend-neutral path replaces an `is native`
routine's body by rebinding its `Code.$!do`, which mutsu models as the
innermost entry of the routine's wrap chain. A by-name call of a wrapped
routine rebuilt the routine's code object from its registry entry on every
call, re-capturing a closure env each time, only to hand the call to the
chain. For a chain that is a bound `$!do` body alone that object is never
run (the bound body does not defer to the declared one), so the object
built for the first call is now kept on the routine's cell and reused;
any edit of the chain (another bind, a `.wrap`, an `.unwrap`) drops it.

A native call (`strlen` in a loop) went from ~185k to ~98k instructions,
and 100k calls from ~3.5 s to ~1.7 s (rakudo: 0.74 s). This is the first
step on #21074's Trie-creation-native, which spends most of its time in
native calls.
