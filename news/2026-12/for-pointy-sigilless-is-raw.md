# A for loop's sigilless pointy parameter takes traits

`for @list -> \x is raw { ... }` was a parse error ("Missing block"): the
`for` statement's own pointy-parameter parser read traits only after a
sigiled parameter. The trait list is now parsed by one helper for both forms,
which lets Spit's `Spit::Metamodel` load (#20637).
