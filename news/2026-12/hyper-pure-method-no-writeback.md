# `@a».WHICH.join` skips the array writeback and stringifies ObjAt first

A hyper method call on an array variable wrote its elements back into the
array after every call, so that a mutating method such as `@a»++` reaches the
variable. It also did this for pure methods like `@a».WHICH`, where it
rebuilt the array with exactly the elements it already held. The writeback
is now skipped when no element changed.

Stringifying an `ObjAt` (every `.WHICH` result, as joined into identity
strings and memo keys) now checks the class first, ahead of the attribute
probes and the exception test that can never match it.

Together this takes `@a».WHICH.join('|')` on a two-element array from about
33k to 28k instructions.
