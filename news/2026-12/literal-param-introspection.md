# A literal parameter renders as its literal in `Parameter` and `Signature`

`sub f(1, $x)` showed its internal placeholder through introspection:
`&f.signature.raku` was `:(Int $__literal__, $x)` and the parameter's `.name`
was `$__literal__` (#21310). A literal parameter binds no variable, so its
`.name` is now empty, and `Parameter.raku` and `Signature.raku` render the
literal itself (`:(1, $x)`, `:("a")`), as rakudo does. `Parameter.raku` moved
out of the oversized `signature.rs` into `signature_param_raku.rs`, and it no
longer recognizes a literal parameter by its placeholder name.
