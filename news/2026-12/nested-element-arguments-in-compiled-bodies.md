# `$f(%h<a>[$i])` keeps a compiled method body running

A nested element passed to a code value first asks whether the callee binds the
element's container. A compiled method body did not know that question and left
its machine code at the call. It now answers it for a callee whose parameters
take plain values, and hands over to the interpreter's frame for one with an
`is rw` or `is raw` parameter, or for a bare block, whose topic is the element
itself.
