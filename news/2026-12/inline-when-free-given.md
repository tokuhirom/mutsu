# Inline when-free given and with bodies

A `given` or `with` body whose topic is held in a local slot and which needs
no clause handler now runs in its enclosing bytecode range. Paired enter and
leave instructions preserve the topic binding and body result. Exceptions,
returns and loop control restore the binding as they leave the range.
