# A BEGIN nested in an EVAL'd unit runs at parse time

The parse-time loader used to decline every `BEGIN` nested in a block, a
routine or a class of a string `EVAL`, reporting "a nested BEGIN of an EVAL
unit". Such a `BEGIN` stayed in the EVAL's BEGIN-time prologue.

It now takes the route a `Str.AST` unit's nested `BEGIN` takes (ADR-18342
amendment 1). It reaches the variables of the scopes around it through
parse-time copies, the EVAL caller's lexicals by name, and, under
`no strict`, auto-declared package variables. That last case is now allowed
in an `EVAL` or `Str.AST` unit too, not only in the program. What the `BEGIN`
leaves in a block variable goes to its replay, which the prologue's lifting
makes the variable's static value. So a block or routine variable starts from
it, and the variable's own initializer still runs later, as on rakudo.

A nested `BEGIN` that reaches a variable of the EVAL unit's top level is still
declined. That variable is a parse-time copy, not a unit-pad container the unit
adopts, so the replay would bind its bare value and make it read-only.

On `t/` and the whitelisted roast, the BEGINs the loader declines dropped
from 74 to 65.
