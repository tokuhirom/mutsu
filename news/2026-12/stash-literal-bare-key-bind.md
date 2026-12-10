# A literal bare key bound into a package stash is the stash entry itself

`GLOBAL::{"a"} := 1` and `Foo::<a> := 1` compiled to the scalar bind
`$GLOBAL::a := 1`. The stash then listed the key as `$a`, and `GLOBAL::<a>`
read `(Any)`. Only an uppercase-leading key looked right, because the listing
guesses that such a key is a term.

A literal bare-key bind now takes the same store as the run-time-key form
`Foo::{$k} := 1`. That store installs the entry `a` as a term, keeps a bound
variable's container, and lists the key unsigiled, as rakudo does (#20920).
