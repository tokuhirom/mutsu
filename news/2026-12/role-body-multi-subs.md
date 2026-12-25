# Same-named `multi sub`s in two role bodies stay apart

A role body's `multi sub f` was pooled with the `multi sub f` of another role, or
of the class composing it, and a call died with "Ambiguous call to 'f(Int)'"
(#24148). Each role body now has its own family: in a class, a pun and a mixin,
with a `proto`, and where one role does another. The last also holds for a plain
`sub` of one name in both roles.

A role method that reads the role body's `$Local` no longer gets the type
`Local` when a type of that name is declared in or around the role.
