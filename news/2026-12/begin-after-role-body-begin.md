# A routine `BEGIN` after a role's kept `BEGIN` writes the unit's variable

A `BEGIN` in a role body that reads `$?ROLE` stays in the role, which the
unit declares in its BEGIN prologue. The prologue's lifting of nested `BEGIN`s
still treated it as an effect it could not order, and kept every later nested
`BEGIN` out of the prologue. A `BEGIN` in a routine then ran when the hoisted
routine registered, before the mainline declared the variable it wrote, so
`role N { BEGIN $?ROLE }; my $count; sub declares { BEGIN $count++; 1 }; say
$count` said `(Any)`. Since #21001 the role's `BEGIN` runs once, as the
prologue declares the role, in source order with the lifted ones, so a role
of the unit's top level no longer stops the lifting.

Closes #21005.
