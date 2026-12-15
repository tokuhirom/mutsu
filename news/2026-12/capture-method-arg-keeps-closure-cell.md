# A `|c` method call no longer detaches a closure's captured variable

Calling a method that takes a `|c` capture with a closure's captured outer
variable (`B.m($buffer)` inside a pointy block or a `whenever`) wrote the
argument back to the caller's env by replacing the variable's shared cell
with a bare value. The closure kept writing the cell, so `$buffer = ...`
after the call was lost to every by-name reader. Stomp's message loop
(`while Grammar.subparse($buffer) -> $/ { ...; $buffer .= substr($/.chars) }`
with `method subparse(|c) { nextwith(...) }`) never consumed its buffer and
emitted the same message forever. The writeback now stores through the
cell, as the sub-call path already did. Stomp passes again.
