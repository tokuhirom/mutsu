# `will complain`

`use experimental :will-complain` allows `will complain { ... }` on a
variable, a declaration group, an attribute, a parameter, a subset, a class, a
grammar, a module and an enum. When a type check fails against the declaration,
the block is called with the refused value and what it returns ends the message:
`Type check failed in assignment to $x; ...`. Before, the clause was a parse
error, or it was read and dropped (#23262).
