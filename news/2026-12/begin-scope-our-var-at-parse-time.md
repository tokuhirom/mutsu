# A BEGIN that reaches a block's `our` variable runs at parse time

`{ our %Store; BEGIN %Store = (a => 1); ... }` and
`module M { our @T; BEGIN @T = (7, 8) }` used to be refused by the parse-time
loader, so they stayed in the BEGIN-time prologue.

The parser's scope table now records a plain `our` declaration of a block, a
routine or a package body together with its stash entry's name
(`DeclReach::Our`). That name is `%Store` for `GLOBAL` and `@M::T` for a
package. For the run of a `BEGIN` that reaches the variable, the loader binds
the lexical name to the stash entry. If no earlier `BEGIN` made the entry, the
loader first publishes it in its static state. That state is a named Scalar
cell (as the declaration of an `our` scalar makes), an empty `Array` or an
empty `Hash`. Whatever the run leaves goes back to the entry, and the
declaration adopts it when it runs (ADR-20414 B1).

A `BEGIN` that reaches both such an entry and a parse-time copy of a block's
`my` variable is still kept in the prologue. What it stores in the entry
outlives the run and could hold the copy.

Filed along the way: #20731. A nested `BEGIN` that assigns a block scalar
named like a type (`{ my $Int; BEGIN $Int = 6 }`) dies with
`X::Assignment::RO`.
