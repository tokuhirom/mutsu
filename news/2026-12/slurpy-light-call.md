# Calls of subs with a `*@r` or `*%o` parameter take the light frame

A sub whose signature ends in a plain `*@rest`, `*%opts` or both was always
called through the general binder. The surplus arguments are now packed into the
slurpy's own array first, and the call then runs on the same light frame as one
without a slurpy. Arguments that need code to flatten (a range, a `Seq`, a hash,
or an iterating object) and calls that pass named arguments keep the general binder.

Two wrong answers are fixed along the way: `temp` on a module's file-scope
variable was not undone when a sub with a plain parameter returned, and a method's
`*@r` took an object that does `Iterable` as one element.
