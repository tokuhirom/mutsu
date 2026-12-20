# Faster `$obj ~~ Type` on instances, and native calls resolve their symbol once

`$obj ~~ T` for an object against a type object now skips the general
smartmatch protocol on a repeat. The `~~` type lane gives the type-check
memo's answer when the pair was answered by the protocol's nominal type test
and the type has no `ACCEPTS` of its own. The memo also covers `T:D` for
objects, which are always definite. The lane now also reads a type that a
module's `sub EXPORT` binds as a term, such as NativeCall's `CArray`, and
answers `$c ~~ CArray[num64]` for an object of that very parameterization.
On a `CArray`, `$c ~~ Positional:D` went from ~9.1k to ~2.9k instructions,
`$c ~~ CArray` from ~7.9k to ~2.6k and `$c ~~ CArray[num64]` from ~13.9k to
~4.1k. At run time such an imported type name is read from a local slot or a
term, and the lane now reads it there too.

A call to an `is native` routine resolves its library and symbol on the first
call and keeps the address, instead of looking them up again on every call.
It also no longer copies the call descriptor per call. The library cache had
also leaked a copy of the library's name on every call; that is fixed.

Both were found in Anton's Find-clusters benchmark (#21074), whose
`euclidean-distance` does five such matches and one native call per call.
