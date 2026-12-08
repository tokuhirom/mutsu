# A BEGIN after a use that imports an operator runs at parse time

A statement-form `BEGIN` after a `use` that imports an operator used to wait
for the BEGIN-time prologue. Run at parse time, it applied a built-in
operator whose `proto` the module exports as if the proto did not shadow the
core one: `42.2 div 9` fell back to the core `div` instead of raising
`X::Multi::NoMatch`. The `BEGIN`'s fragment now repeats such a `use`, and its
import binds the module's operator family in the fragment's own import set,
as the program's run does. So the `BEGIN` runs when the parser reaches it
(ADR-20414) and gives rakudo's answer (#20510).
