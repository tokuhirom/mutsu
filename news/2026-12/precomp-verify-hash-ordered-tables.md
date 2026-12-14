# A warm load under precomp verify no longer trips on two more hash orders

Alongside the fix for the nightly `precomp-verify` job (#21347, the
frame-lexical call table and the stored-plan check), a second pass over
`t/` on a warm cache under `MUTSU_PRECOMP_VERIFY=1` found two more parts of
a compiled module that were written in a hash's iteration order. That order
changes from process to process, so the cached compile and a fresh one
differed and the load stopped with status 70. The nightly job does not show
them, because its cache starts empty.

- The rows of a `MY::`/`LEXICAL::` stash spec followed a scope's hash map.
  They are now emitted sorted by name.
- The serialized entries of a hash, set, bag or mix constant, and an
  instance's attributes, followed a std `HashMap`. They are now written
  sorted by key. The wire format is the map's own, so decoding is unchanged.

The last mismatch that pass found, a parameter's compiled chunks in
ScopedDeclaratorSlang, is #22186.
