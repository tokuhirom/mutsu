# Methods with plain named parameters take the lean frame

A planned method call runs in the lean frame only when every parameter is a plain
positional one. A single named parameter in the signature, such as `:$x` or
`Bool :$merge-clones = True`, sent every call to the general fast binder. That
happened even when the caller did not pass the argument, and the general binder
cost four to six times as much per call.

Raku modules declare named options on most of their methods, so this affected a
lot of ordinary code. Anton's `ML::TriesWithFrequencies` (Trie-creation in
#21074) is one example: its recursive `merge` takes `Bool :$merge-clones = True`.

The lean frame now also binds an optional, non-attributive named scalar
parameter, through the same shared named arm (`bind_named_param_fast`) that the
other fast binders use. The parameter may be untyped with no default, or have a
precomputed plan (`MethodDef::named_fast`): a builtin type and/or a constant
default. On each call the frame checks the argument the same way the fast
binder's gate does. A computed default, a trait, a `where` clause, an alias or a
required named parameter still goes to the general binder.
