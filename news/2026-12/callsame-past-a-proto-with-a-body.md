# `callsame` under a proto method with a body reaches the built-in method

In a class with `proto method clone(|) { say "p"; {*} }`, a `callsame` in the
`multi method clone` that the proto picks answered `Nil`. It now reaches
`Mu.clone`, and in the same way the built-in `gist`, `raku` and `new`, the
methods of a built-in parent (`is Array`) and `Grammar.parse`.

When nothing is behind such a method, the deferral ends there with `Nil`. mutsu
took the next candidate of the method that made the call.
