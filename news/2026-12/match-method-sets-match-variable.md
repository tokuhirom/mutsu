# `.match` resets `$/` when it does not match

`"a".match(/a/); "a".match(/b/); say $/` printed `｢a｣`: a failed `.match` left the previous result in `$/` and `$0`.
`$/` is now `Nil` after one, or an empty list with `:g`, `:ov`, `:ex`, `:x` or a list of `:nth`, as in Rakudo.

`.match`, `.subst` and `.subst-mutate` also set the `$/` of a scope that declares its own (`my $/; "foo".match(/foo/)`), which only `~~` did (#23678).
