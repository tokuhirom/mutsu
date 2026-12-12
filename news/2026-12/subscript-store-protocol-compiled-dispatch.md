# Subscript store protocol calls run through the compiled resolver

`$obj<k> = v`, `$obj[i] = v` and `%obj<k> := $var` on an object with its own `ASSIGN-KEY`,
`ASSIGN-POS` or `BIND-*` method used to call it by name through the runtime dispatcher. The
same held for a role mixed onto a Hash that overrides `ASSIGN-KEY`, the inner store of a
chained `$obj[0]<k> = v`, and a QuantHash reached through an expression. These store sites
now dispatch through the compiled method resolver, as the neighbouring key-slice store already
did, so a user method runs as compiled bytecode through the method caches. A receiver with no
user method still reaches the same by-name tail. The slow-path ratchet drops from 89 to 82
call sites. Part of #20195.
