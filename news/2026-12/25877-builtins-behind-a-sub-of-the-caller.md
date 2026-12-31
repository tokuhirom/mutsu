# A sub of the caller no longer answers for a built-in routine

`sub up { uc("a") }; { my sub uc($a) { "mine" }; up() }` answers `A`: a sub, a
method or a closure that calls or reads a built-in routine means that routine,
whatever the scope that calls it declares (#25877). `&CORE::push` and
`&CORE::sum` run the built-in routine beside a `sub push` or `sub sum`.
