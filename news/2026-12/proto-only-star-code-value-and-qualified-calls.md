# Faster `{*}`-only proto calls through a code value or a qualified name

A call to a `{*}`-only proto sub through a code value (`&f(...)`,
`my &g = &f; g(...)`) or through its package-qualified name
(`Mod::f(...)`) took the general proto path on every call. That path saved
and restored the caller's environment, bound the proto's own signature,
pushed a hidden proto frame, walked all candidates again to build the
`nextsame` chain, and bound the winner through the general named binder.

Now:

- an only-star proto with no `is rw` / `is raw` parameter dispatches straight
  to its candidates without a frame of its own, as a `proto method` already
  did;
- the winner runs through the compiled multi-candidate entry, which reuses the
  memoized candidate list for `callsame` / `nextsame` and takes the light
  binders;
- a qualified call remembers its winner per argument-type key, unless a
  candidate has a value-dependent parameter (`where`, subset, literal).

On a module's `proto f(|) {*}` with an `(@a, @b)` candidate, a call through
`&f` went from 14.4 to 7.3 µs and a qualified call from 7.4 to 5.2 µs. The
seeded Find-clusters benchmark went from about 22.1 s to 20.3 s.
