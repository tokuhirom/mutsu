# A container method on a `$` attribute holding a Hash reaches the instance

`has $!kw = {}; method go { $!kw.push(...) }` lost the push when the
attribute had been set by its default, by `BUILD` or by another method. The
mutating-method call kept its attribute snapshot only for `@!`/`%!`
attributes, so the push changed the frame's copy and never reached the
instance. A `$` attribute that holds a Hash or an Array now gets the same
snapshot and write-back as an element store (`$!kw<k> = v`) already did.

Context's `t/basic.t` now passes: its `set` method appends to a
`has Hash[Mu,Any] $!kv` that `BUILD` sets (#20948).
