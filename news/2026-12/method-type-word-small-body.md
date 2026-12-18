# Small methods that name a type run in the light method frame

A small method body that names a type, such as `method empty { Node }` or
`method mk($v) { Node.new(:$v) }`, used to keep the method in mutsu's heavier frame, because
the type word was looked up by name. After its first calls, such a body now runs in the slot
frame with the type object it resolved, while no frame declares a lexical of that name and no
type has been declared since. A method that returns a type word costs about a quarter less
(about 9,400 to 6,900 instructions). Part of #18267 (ADR-22636).
